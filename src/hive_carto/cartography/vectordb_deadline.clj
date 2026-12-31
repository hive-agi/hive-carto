;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb-deadline
  "Deadlines and the circuit breaker for reads against a vector store slot.

   The :carto store speaks gRPC to Qdrant, and those calls carry no deadline
   of their own. On 2026-09-21 the Qdrant process died while its container
   still reported healthy, and 18 threads sat in the facade's read calls for
   twenty minutes: carto did not degrade, it HUNG, and every caller hung with
   it (note 20260921132603-370995e6).

   A read therefore runs under a deadline. On expiry it throws the same shape
   an absent store throws, because that is what has happened: the store is
   not answering. It does NOT return nil. nil is a legitimate answer here,
   \"no such entry\", and get-entry-by-id feeding the dedupe path would turn a
   stalled store into duplicate snippets, which is worse than a loud failure.

   The deadline alone still charges every caller its own wait, so the reads
   also pass a per-slot breaker (`store-breaker`): after a missed deadline the
   slot refuses reads at once, with the same error, until a probe is answered.
   The breaker judges the STORE, not the caller: a read whose caller gave up
   early is still watched to its deadline, and a search, whose silence may be
   the embedder's, opens a circuit of its own rather than the slot's.

   Writes are deliberately left alone: a write that has already reached Qdrant
   must not be retried or reported failed on a timer.

   Moved out of vectordb-facade on 2026-10-13 to keep that namespace under
   400 lines."
  (:require [clojure.string :as str]
            [hive-carto.cartography.store-breaker :as breaker]
            [hive-spi.log.ports :as log]))

(def read-deadline-ms
  "Deadline for a single carto read. Measured 2026-09-21 against a healthy
   local Qdrant holding 1.4M points: a point read and a 100-point filtered
   scroll both answered in 3 to 17ms. 15s is roughly 900x that, so only a
   store that has stopped answering can reach it.
   Override with HIVE_CARTO_READ_DEADLINE_MS."
  15000)

(def search-deadline-ms
  "Deadline for a semantic search, which embeds the query before it queries.
   Measured the same day: a warm ollama embed took 0.1 to 0.35s and a COLD
   one, the first call after model load, took 5.8s. 60s leaves an order of
   magnitude over the cold path.
   Override with HIVE_CARTO_SEARCH_DEADLINE_MS."
  60000)

(defn- env-deadline
  [var-name fallback]
  (or (when-let [raw (System/getenv var-name)]
        (when-let [parsed (parse-long (str/trim raw))]
          (when (pos? parsed) parsed)))
      fallback))

(def ^:dynamic *read-deadline-ms*
  "The live read deadline, seeded from the environment at load. Dynamic so a
   test can shorten it without a 15s wait, and so an operator can widen it for
   one call path without restarting."
  (env-deadline "HIVE_CARTO_READ_DEADLINE_MS" read-deadline-ms))

(def ^:dynamic *search-deadline-ms*
  "The live search deadline, seeded from the environment at load."
  (env-deadline "HIVE_CARTO_SEARCH_DEADLINE_MS" search-deadline-ms))

(def ^:dynamic *lookup-deadline-ms*
  "The live deadline of a stored-vector lookup (`vectordb.reuse`). Shorter
   than a read's: its caller has another way to the same vectors, so a late
   answer is worth less than none. Measured 2026-12-25 on 3.2M points under
   load: 200 hashes with their 2560-d vectors in 0.6 to 0.9s.
   Override with HIVE_CARTO_LOOKUP_DEADLINE_MS."
  (env-deadline "HIVE_CARTO_LOOKUP_DEADLINE_MS" 5000))

(defn- deadline-for
  [kind]
  (case kind
    :search *search-deadline-ms*
    :lookup *lookup-deadline-ms*
    *read-deadline-ms*))

(defn- unresponsive
  [slot op ms message extra]
  (ex-info message
           (merge {:error       :carto/vector-store-unresponsive
                   :op          op
                   :deadline-ms ms
                   :slot        slot}
                  extra)))

(defn- circuits
  "The breaker circuits a read of `kind` against `slot` passes, in the order
   they are asked, as [key conclusive?] pairs.

   A point read passes the slot's circuit alone. A search embeds its query
   before it queries, so its silence may be the embedder's: it passes a
   circuit of its own, [slot :search], and then the slot's. `conclusive?`
   says whether a missed deadline counts against that circuit. A search's
   does not count against the slot, or one hung embed would refuse every
   point read of a healthy store for a whole window. A stored-vector lookup
   passes [slot :lookup] first for a like reason: its deadline is shorter
   than a read's, so missing it does not prove the store dead."
  [slot kind]
  (if (= :read kind)
    [[slot true]]
    [[[slot kind] true] [slot false]]))

(defn- settle-all!
  "Settle every permit with `outcome`. A missed deadline is reported as
   :threw, which neither opens nor closes, to a circuit it is not conclusive
   for; there it only hands a probe back."
  [permits outcome]
  (doseq [[key ticket conclusive? owner] permits]
    (breaker/settle! key
                     (if (and (= :expired outcome) (not conclusive?))
                       :threw
                       outcome)
                     ticket
                     owner)))

(defn- admit-all!
  "Ask every circuit of a `kind` read against `slot`, sent to the store
   `owner` names. {:permits [...]} when all admit it, else {:refused m},
   having released the circuits that had already admitted it: one of them may
   have given this call its probe."
  [slot kind owner]
  (reduce (fn [acc [key conclusive?]]
            (let [{:keys [ticket refused]} (breaker/admit! key owner)]
              (if refused
                (do (settle-all! (:permits acc) :threw)
                    (reduced {:refused (assoc refused :breaker/circuit key)}))
                (update acc :permits conj [key ticket conclusive? owner]))))
          {:permits []}
          (circuits slot kind)))

(defn- settle-abandoned!
  "The caller of `pending` was interrupted `waited-ms` into a deadline of
   `ms`. It is gone, but its read is still out, and whether the store answers
   it inside the deadline is exactly what the breaker needs to know. Wait out
   the rest on another thread and settle the read as it ends.

   Settling it :threw on the spot, as if nothing had been learned, meant a
   caller whose own budget is shorter than the deadline never opened the
   breaker: every such call reached a dead store and waited its full budget."
  [pending permits ms waited-ms]
  (future
    (let [outcome (try
                    (if (= ::timeout (deref pending (max 0 (- ms waited-ms)) ::timeout))
                      :expired
                      :answered)
                    (catch Throwable _ :threw))]
      (when (= :expired outcome)
        (future-cancel pending))
      (settle-all! permits outcome))))

(defn- log-missed!
  "Log a missed deadline of a `kind` read. A lookup's is not logged: the
   breaker it opens already says so, and its caller goes on without it."
  [kind op ms]
  (when-not (= :lookup kind)
    (log/warn "carto vector store did not answer" op "within" ms "ms")))

(defn with-deadline
  "Run `thunk`, a read against store `slot`, under the deadline for `kind`
   (:read or :search) and behind the slot's breaker.

   Returns its value, propagates its exception UNCHANGED, and on expiry throws
   ex-info :carto/vector-store-unresponsive.

   While a breaker circuit the read passes is open `thunk` is NOT run: the
   call throws the same :carto/vector-store-unresponsive at once, with
   `:breaker/open? true`, `:breaker/state`, `:breaker/retry-after-ms` and
   `:breaker/circuit` (which circuit refused: `slot`, or [slot :search])
   added. A dead store thus costs one deadline per breaker window rather than
   one per call. See `circuits` for why a search has a circuit of its own.

   `owner` names the store behind `slot`; the facade passes the installed
   :memory/store port. When it changes, the slot's circuits start over rather
   than inherit what the previous store did (`store-breaker/adopt`), so a new
   store, after a reload or in the next test, is never refused for a circuit
   an old one opened. The 4-arity names no owner.

   The unwrapping matters: the work runs on a future, so a store that throws
   comes back as an ExecutionException around the real cause, and a caller
   that catches ExceptionInfo would stop seeing the error it already handles.
   Adding a deadline must not change what a failure looks like.

   Every admitted read is settled on every way out, including a caller that
   is interrupted first (`settle-abandoned!`) and a future that could not be
   launched: an unsettled probe would refuse the slot's reads for good.

   The work is cancelled on expiry, but the thread it blocked may stay parked
   until the store answers or the connection drops: this bounds the CALLER,
   not the socket. Bounding the socket is the store adapter's job (a gRPC
   call deadline)."
  ([slot op kind thunk] (with-deadline slot op kind thunk nil))
  ([slot op kind thunk owner]
   (let [ms (deadline-for kind)
         {:keys [permits refused]} (admit-all! slot kind owner)]
     (when refused
       (throw (unresponsive slot op ms
                            (str "The " slot " vector store is not answering; "
                                 op " was not sent (breaker "
                                 (name (:breaker/state refused)) ")")
                            refused)))
     (let [started (System/nanoTime)
           pending (try
                     (future (thunk))
                     (catch Throwable t
                       (settle-all! permits :threw)
                       (throw t)))
           result  (try
                     (deref pending ms ::timeout)
                     (catch java.util.concurrent.ExecutionException e
                       (settle-all! permits :threw)
                       (throw (or (ex-cause e) e)))
                     (catch InterruptedException e
                       (try
                         (settle-abandoned! pending permits ms
                                            (quot (- (System/nanoTime) started) 1000000))
                         (catch Throwable _
                           (future-cancel pending)
                           (settle-all! permits :threw)))
                       (throw e))
                     (catch Throwable t
                       (future-cancel pending)
                       (settle-all! permits :threw)
                       (throw t)))]
       (if (= ::timeout result)
         (do
           (future-cancel pending)
           (settle-all! permits :expired)
           (log-missed! kind op ms)
           (throw (unresponsive slot op ms
                                (str "The " slot " vector store did not answer "
                                     op " within " ms "ms")
                                nil)))
         (do
           (settle-all! permits :answered)
           result))))))
