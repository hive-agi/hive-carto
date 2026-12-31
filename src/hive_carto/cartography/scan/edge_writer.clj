;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.edge-writer
  "L3 edge-write pipeline for codebase cartography (stratified design).

   Chunked, back-pressured persistence of KG-edge entity-maps. Depends ONLY on
   the `IEdgeTransactor` port (DIP) and the pure edge promoters in `scan.edge`
   — no requiring-resolve, no state, no slot knowledge. The concrete transactor
   is injected by the composition root (`scan.adapters/resolve-edge-transact`,
   which builds a `SlotEdgeTransactor`). `IEdgeTransactor` lives in
   `scan.ports` (L1).

   CPPB shape: collectors Promote edge-maps (scan.edge) -> this ns Persists them
   via the port -> Broadcasts one summary log line per batch."
  (:require [hive-carto.cartography.scan.edge :as edge]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-spi.log.ports :as log]))

(defn- write-edge-chunks!
  "Transact pre-partitioned edge chunks one at a time via `transactor`,
   `Thread/yield`-ing between chunks for backpressure. Returns
   `{:committed N :chunks-ok N :chunks-err N}`.

   `:committed` is the total committed DATOM count, derived from each tx-report's
   `:added` datoms — NOT `(count tx-data)`, because the async coalescing queue +
   `r/rescue nil` swallow AssertionError (e.g. a stale IKGStore protocol
   reference) silently and would otherwise leave the caller thinking writes
   succeeded when zero datoms landed.

   Per-chunk errors are isolated (logged, non-fatal) — so a mid-write bridge blip
   commits some chunks and drops others. `:chunks-err` is the COMPLETENESS
   signal: >0 means edges in this seq never reached the store, and the caller
   MUST NOT treat the write as complete (a reconcile sweep would retract exactly
   those edges). `total-req`/`n-chunks` drive the one summary log line."
  [transactor chunks scope now total-req n-chunks]
  (loop [remaining   chunks
         chunk-idx   0
         committed   0
         chunks-ok   0
         chunks-err  0]
    (if-let [chunk (first remaining)]
      (let [tx-data    (mapv #(edge/->kg-edge-tx now scope %) chunk)
            chunk-r    (try
                         (let [tx-report (ports/-transact-edges! transactor tx-data)]
                           {:ok (count (filter :added (:tx-data tx-report)))})
                         (catch Exception e
                           (log/error "KG edge chunk" (inc chunk-idx) "/" n-chunks
                                      "failed:" (ex-message e))
                           {:err (ex-message e)}))]
        (Thread/yield)
        (recur (rest remaining)
               (inc chunk-idx)
               (+ committed (or (:ok chunk-r) 0))
               (if (:ok chunk-r) (inc chunks-ok) chunks-ok)
               (if (:err chunk-r) (inc chunks-err) chunks-err)))
      (do
        (cond
          (zero? committed)
          (log/error "Batch KG edge write committed 0 datoms despite"
                     total-req "requested across" n-chunks "chunks —"
                     "tx-reports had no :added datoms. Likely causes:"
                     "stale IKGStore protocol, writer queue full,"
                     "or backend rejected every batch.")

          (pos? chunks-err)
          (log/warn "Batch committed" committed "KG datoms for" total-req
                    "edges across" n-chunks "chunks ("
                    chunks-err "chunk(s) failed —"
                    chunks-ok "chunk(s) succeeded) — write is INCOMPLETE,"
                    "reconcile must be skipped")

          :else
          (log/info "Batch committed" committed "KG datoms for" total-req
                    "edges across" n-chunks "chunks"))
        {:committed committed :chunks-ok chunks-ok :chunks-err chunks-err}))))

(defn batch-add-kg-edges!
  "Batch-create KG edges via synchronous transact, chunked for backpressure.

   Splits `edge-maps` into `scan.edge/kg-edge-chunk-size`-sized sub-batches and
   transacts each independently (see `write-edge-chunks!`). Returns the total
   committed datom count, or nil when the bridge is unavailable.

   `resolve-transactor` is a 0-arg thunk yielding an `IEdgeTransactor` (or nil),
   injected lazily so no resolution happens when the bridge is absent.

   Per-edge provenance: :source-type and :confidence are read from each edge
   map (defaults :automated / 0.9 for back-compat). Lets collectors tag their
   output (call-edges 0.95, proto-edges 1.0) and future overlays (macroexpand
   0.85, runtime 0.7) without changing this fn.

   Retained (unchanged scalar return via the scan facade shim) for back-compat;
   the scan edge phase uses `stream-edges!` per-collector instead — it both
   avoids concatenating vectors AND surfaces the :chunks-err completeness signal
   this fn discards."
  [resolve-transactor edge-maps scope]
  (when-let [transactor (resolve-transactor)]
    (let [now    (java.util.Date.)
          chunks (partition-all edge/kg-edge-chunk-size edge-maps)]
      (:committed (write-edge-chunks! transactor chunks scope now
                                      (count edge-maps) (count chunks))))))

(defn stream-edges!
  "Write ONE collector's edge seq via the chunked writer; returns
   `{:committed N :requested N :chunks-err N :legacy-aggregate-ids [...]
     :legacy-aggregate-locations [...]}`.

   `:committed` is a DATOM count, `:requested` an EDGE count — different units,
   never comparable. `:chunks-err` is the completeness signal: >0 means some
   edges never reached the store (see write-edge-chunks!), so the caller must
   treat the write as INCOMPLETE and skip the reconcile sweep.

   The memory point: the caller realizes and writes each collector's output
   in turn and DROPS it before the next, so peak edge heap is a single
   collector's vector + one `kg-edge-chunk-size` chunk — never the
   concatenation of call+proto+macroexpand edges that the old
   `(-> [] (into ...) (into ...) (into ...))` held all at once. Returns
   `:committed 0` (not nil) when the seq is empty or the bridge is absent so
   callers can sum across collectors uniformly.

   `resolve-transactor` is a 0-arg thunk yielding an `IEdgeTransactor` (or nil),
   invoked only for a non-empty seq (matches the original no-resolve-on-empty
   path)."
  [resolve-transactor edge-seq scope]
  (let [requested                  (count edge-seq)
        legacy-aggregate-ids       (edge/superseded-aggregate-edge-ids scope edge-seq)
        legacy-aggregate-locations (edge/superseded-located-aggregate-selectors edge-seq)]
    (if (zero? requested)
      {:committed 0 :requested 0 :chunks-err 0
       :legacy-aggregate-ids [] :legacy-aggregate-locations []}
      (if-let [transactor (resolve-transactor)]
        (let [now    (java.util.Date.)
              chunks (partition-all edge/kg-edge-chunk-size edge-seq)
              r      (write-edge-chunks! transactor chunks scope now
                                         requested (count chunks))]
          {:committed  (long (or (:committed r) 0))
           :requested  requested
           :chunks-err (long (or (:chunks-err r) 0))
           ;; The scan root applies these only after every family reaches a
           ;; complete write outcome; carrying data here keeps persistence and
           ;; destructive migration separate.
           :legacy-aggregate-ids       legacy-aggregate-ids
           :legacy-aggregate-locations legacy-aggregate-locations})
        {:committed 0 :requested requested :chunks-err 0
         :legacy-aggregate-ids       legacy-aggregate-ids
         :legacy-aggregate-locations legacy-aggregate-locations}))))
