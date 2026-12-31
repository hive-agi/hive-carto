;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.store-breaker
  "Circuit breaker for reads against a store slot, one breaker per slot.

   A read deadline bounds ONE call. Without a breaker a dead store costs that
   deadline again on every call, and on 2026-09-21 that was 18 threads each
   waiting out their own. With it the first missed deadline opens the slot,
   every later read is refused at once, and after `*window-ms*` exactly one
   caller is let through as a probe.

   States: :closed (reads pass) | :open (reads refused) | :half-open (one
   probe in flight, every other read refused).

   A call settles with one of three outcomes:
     :answered  the store returned a value. Closes the breaker.
     :expired   the deadline passed. Counts toward `*threshold*`; a probe
                that expires reopens the slot for a full window.
     :threw     the store raised. That is not silence, so it never opens the
                breaker, and it is not an answer, so it never closes one: a
                probe that throws hands the probe to the next caller.

   Reads overlap, so a call may settle into a slot that has opened, and even
   recovered, since it was sent. Each admission therefore carries a `ticket`
   (the slot's epoch), and an expiry or throw from an earlier epoch is
   ignored; see `settle`.

   The state machine is the same one hive-qdrant.circuit runs. That namespace
   could not be reused: it is one process-wide breaker rather than one per
   slot, and hive-carto does not depend on a store adapter. The breaker in
   anchor-annotate is private to its provider port and has no probe state.

   `admit` and `settle` are pure; `admit!` and `settle!` apply them to the
   slot table. Leaf: requires no other carto namespace."
  (:require [clojure.string :as str]
            [hive-spi.log.ports :as log]))

(def threshold
  "Consecutive missed deadlines that open a slot. One: a read deadline is
   already some 900 times a healthy answer, so a single miss is not noise, and
   any larger number charges the caller that many deadlines per window.
   Override with HIVE_CARTO_BREAKER_THRESHOLD."
  1)

(def window-ms
  "How long an open slot refuses reads before it admits one probe. A dead
   store therefore costs one deadline per window plus the deadline itself.
   Override with HIVE_CARTO_BREAKER_WINDOW_MS."
  60000)

(defn- env-pos-long
  [var-name fallback]
  (or (when-let [raw (System/getenv var-name)]
        (when-let [parsed (parse-long (str/trim raw))]
          (when (pos? parsed) parsed)))
      fallback))

(def ^:dynamic *threshold*
  "The live threshold, seeded from the environment at load."
  (env-pos-long "HIVE_CARTO_BREAKER_THRESHOLD" threshold))

(def ^:dynamic *window-ms*
  "The live window, seeded from the environment at load."
  (env-pos-long "HIVE_CARTO_BREAKER_WINDOW_MS" window-ms))

(def ^:dynamic *now*
  "Clock, in epoch milliseconds. Dynamic so a test can step time."
  #(System/currentTimeMillis))

(def closed
  "The state of a slot that has never failed. `:epoch` counts how many times
   the slot has opened from :closed; see `ticket`."
  {:state :closed :failures 0 :opened-at nil :epoch 0})

;;; ============================================================================
;;; Pure state machine
;;; ============================================================================

(defn admit
  "State of a slot after a caller asks to read at `now`. Only one transition
   happens here: an :open slot whose window has elapsed becomes :half-open,
   and the caller that made it so is the probe."
  [state now window]
  (if (and (= :open (:state state))
           (>= (- now (:opened-at state)) window))
    (assoc state :state :half-open)
    state))

(defn admitted?
  "True when the caller that moved a slot from `before` to `after` may read:
   the slot is closed, or this caller is the one that took the probe."
  [before after]
  (or (= :closed (:state after))
      (and (= :open (:state before))
           (= :half-open (:state after)))))

(defn retry-after-ms
  "Milliseconds until `state` next admits a probe. 0 while a probe is in
   flight, because its outcome decides."
  [state now window]
  (if (= :open (:state state))
    (max 0 (- window (- now (:opened-at state))))
    0))

(defn ticket
  "What a call admitted into `state` carries to its settlement: the slot's
   epoch at admission. `settle` compares it with the epoch then."
  [state]
  (:epoch state 0))

(defn settle
  "State of a slot after a call it admitted ended with `outcome` at `now`.
   `admitted` is the call's `ticket`; without it the call is taken to have
   been admitted into `state` itself.

   A call admitted in an earlier epoch is STALE: the slot has opened since it
   was sent. Its expiry or throw says nothing about the store as it is now,
   so it changes nothing. Without this a read sent before an outage, expiring
   after the recovery, would reopen a healthy slot for a whole window, and a
   stale throw would hand out a second probe while one is in flight. A stale
   ANSWER still closes the slot: the store answering is the store answering."
  ([state outcome now threshold]
   (settle state outcome now threshold (ticket state)))
  ([state outcome now threshold admitted]
   (let [epoch (ticket state)]
     (cond
       (= :answered outcome)  (assoc closed :epoch epoch)
       (not= admitted epoch)  state
       :else
       (case outcome
         :threw    (if (= :half-open (:state state))
                     (assoc state :state :open)
                     state)
         :expired  (case (:state state)
                     :closed    (let [n (inc (:failures state 0))]
                                  (if (>= n threshold)
                                    {:state :open :failures n :opened-at now
                                     :epoch (inc epoch)}
                                    (assoc state :failures n)))
                     :half-open (assoc state :state :open :opened-at now)
                     :open      state))))))

;;; ============================================================================
;;; Slot table
;;; ============================================================================

(defonce ^:private process-slots (atom {}))

(def ^:dynamic *slots*
  "The slot table in use: an atom of circuit key -> state. The process has
   one. Dynamic so a test binds a table of its own and never opens, probes or
   resets a slot that live reads on other threads are going through. `future`
   conveys the binding, so a bound table follows the work it starts."
  process-slots)

(defn snapshot
  "Current breaker state of `slot`, without the store that owns it.
   Introspection only."
  [slot]
  (dissoc (get @*slots* slot closed) :owner))

(defn owner
  "The store `slot`'s circuit currently judges, or nil. Introspection only."
  [slot]
  (:owner (get @*slots* slot)))

(defn adopt
  "State of a circuit when a read against the store `owner` names reaches it.
   Unchanged when `owner` is nil (the caller names no store) or is the owner
   the state already carries. A circuit no store owns yet is claimed as it
   is. A circuit another store owns starts over, closed, for `owner`, one
   epoch on, so a read still out against the earlier store settles as stale.

   A circuit judges a store but is keyed by a slot NAME, and the store behind
   a name changes whenever the host installs new ports: a reload, or any test
   that installs a store of its own. What an earlier store did says nothing
   about the one installed now, so its open circuit is not inherited."
  [state owner]
  (cond
    (or (nil? owner) (identical? owner (:owner state))) state
    (nil? (:owner state))                               (assoc state :owner owner)
    :else (assoc closed :owner owner :epoch (inc (ticket state)))))

(defn admit!
  "Ask to read from `slot`. Returns one of:
     {:ticket n}   the read may go ahead; hand `n` back to `settle!`.
     {:refused m}  it may not; `m` is a map to merge into the caller's failure:
                   {:breaker/open? true :breaker/state :open|:half-open
                    :breaker/retry-after-ms n}
   Every admitted read MUST be settled, exactly once: an unsettled probe
   leaves the slot :half-open, which refuses every read and has no timeout.

   `owner` names the store the read is sent to (see `adopt`); pass the same
   one to `settle!`. nil, the default, names none."
  ([slot] (admit! slot nil))
  ([slot owner]
   (let [now    (*now*)
         window *window-ms*
         [before after] (swap-vals! *slots* update slot
                                    #(admit (adopt (or % closed) owner) now window))
         before (adopt (get before slot closed) owner)
         after  (get after slot)]
     (if (admitted? before after)
       {:ticket (ticket after)}
       {:refused {:breaker/open?          true
                  :breaker/state          (:state after)
                  :breaker/retry-after-ms (retry-after-ms after now window)}}))))

(defn settle!
  "Record how a read that `admit!` let through ended: :answered, :expired or
   :threw. `admitted` is the ticket `admit!` gave it and `owner` the store it
   named there. A read whose store has since been replaced changes nothing:
   what the old store did says nothing about the one installed now. Returns
   nil."
  ([slot outcome admitted] (settle! slot outcome admitted nil))
  ([slot outcome admitted owner]
   (let [now       (*now*)
         threshold *threshold*
         step      (fn [state]
                     (let [state (or state closed)]
                       (if (and owner (not (identical? owner (:owner state))))
                         state
                         (cond-> (settle state outcome now threshold admitted)
                           (:owner state) (assoc :owner (:owner state))))))
         [before after] (swap-vals! *slots* update slot step)
         was (:state (get before slot closed))
         is  (:state (get after slot))]
     (when (not= was is)
       (if (= :closed is)
         (log/info "carto store breaker CLOSED for slot" slot "after" was)
         (log/warn "carto store breaker OPEN for slot" slot
                   "for" *window-ms* "ms after" was)))
     nil)))
