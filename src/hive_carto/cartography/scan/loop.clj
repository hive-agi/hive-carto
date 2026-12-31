;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.loop
  "L3 bounded-batch scan loop (HEAP-CRITICAL). The pure, testable core of the
   scan pipeline — `scan-project-core*` — with every effect injected via a plain
   deps-map (mirrors scan.dedupe/batch-add-memory-entries-core* and
   scan.hashes/store-hashes!*).

   Heap discipline (collect -> stream -> DROP): PHASE A pulls + embeds + merges
   ids and mem-checks until all-ids is COMPLETE; PHASE B walks
   `capability/families`, collecting each edge family against (ids-xform-fn
   all-ids), stream-writing it, then DROPPING it — so peak edge heap is one
   collector + one chunk, never the whole set concatenated. The injected
   :write-edges-fn MUST stay eager (returns a small {:committed N :requested N},
   never a lazy seq that retains the edge head); no record may wrap an edge seq.
   `mem-guard/should-abort?` is the only hard (non-injected) dependency."
  (:require [hive-cache.mem-guard :as mem-guard]
            [hive-carto.cartography.scan.capability :as capability]
            [hive-carto.cartography.scan.edge-policy :as edge-policy]))

(declare run-edge-write!)

(defn- batch-certified-files
  "The files in one batch whose every collected form landed in `batch-ids`.

   `batch` is the {:parsed-files :qn->file} accumulator built by
   scan.diagnostics/merge-collected-file. A file certifies when the index took
   every qn attributed to it; a file that parsed to no forms certifies
   vacuously. A file whose parse errored is absent from :parsed-files, and one
   whose embed returned nothing keeps at least one unlanded qn — neither
   certifies.

   This is the evidence a freshness hash may be written against. 'The index
   matches this file' is a strictly stronger claim than 'this file is unchanged
   since we last hashed it', and only the first one licenses a later scan to
   skip the file."
  [{:keys [parsed-files qn->file]} batch-ids]
  (let [uncertified (into #{}
                          (comp (remove (fn [[qn _]] (contains? batch-ids qn)))
                                (map val))
                          qn->file)]
    (into #{} (remove uncertified) parsed-files)))

(defn- batch-unlanded
  "How many of one batch's collected entries `batch-ids` did not take. Pure.
   An entry the embed dropped (a failed or timed-out snippet upsert) has no id
   here, so this is the count the scan must report rather than call done."
  [{:keys [entries]} batch-ids]
  (count (remove #(contains? batch-ids %) (keys entries))))

(defn scan-project-core*
  "Bounded-batch scan core. All IO injected via `deps` (mirrors
   `batch-add-memory-entries-core*`). Public so the batch loop + count
   aggregation + partial-abort + edge-write retry are unit-testable without
   LSP/GPU/KG.

   deps:
     :pull-batch-fn   (fn [] -> {:entries {qn->entry} :errors [str]
                                 :parsed-files #{fp} :qn->file {qn fp}} | nil)
                      Returns the next file-batch (collecting/draining inside),
                      nil when exhausted. The ONLY backpressure source.
                      :parsed-files / :qn->file are OPTIONAL provenance (see
                      scan.diagnostics/merge-collected-file); a batch without
                      them certifies no file, which is the safe answer.
     :embed-fn        (fn [entries] -> {qn->entry-id})   index a batch, small id map.
     :mem-check-fn    (fn [prev] -> {:level :snapshot :heap-pct})  mem-guard/check.
     :throttle-fn     (fn [] -> _)   :soft action (brief back-off, never an explicit GC). Optional.
     :collect-call-fn / :collect-proto-fn / :collect-mxo-fn / :collect-edn-fn
     / :collect-schema-fn
                      (fn [edge-ids] -> [edge-map])   pure collectors.
                      :collect-edn-fn / :collect-schema-fn optional (default
                      (constantly []) — keeps 3-collector callers back-compat;
                      EDN and :has-schema each contribute 0 edges when absent).
     :write-edges-fn  (fn [edge-seq] -> {:committed N :requested N})  stream-edges!.
     :transactor-present-fn (fn [] -> truthy?)  edge-transactor presence probe
                      (DIP port), for classifying a 0-commit as absent vs
                      present-but-zero. Optional (default (constantly true)).
     :sleep-fn        (fn [ms] -> _)   edge-write retry backoff. Optional (noop).
     :max-attempts    int   edge-write attempts before fail-loud. Optional (1).
     :backoff-ms      int   base linear backoff between attempts. Optional (250).
     :set-phase-fn    (fn [phase] -> _)   progress phase. Optional (nil = skip).
     :ids-xform-fn    (fn [all-ids] -> edge-ids)  PHASE-B id map for collectors.
                      Default identity (scan-project!); scan-files! injects the
                      combined existing+new id map for cross-file resolution.
     :n-batches       int   total batch count, for the abort warning 'k/N'.

   PHASE A: pull → embed → merge ids → certify → mem-check. :hard aborts
   (remaining batches NOT pulled — caller must drain leftovers); :soft throttles
   + continues; :ok continues. all-ids is COMPLETE before PHASE B (cross-file
   edges resolve).
   PHASE B (run-edge-write!): collect each edge family against (ids-xform-fn
   all-ids), stream-write it, DROP it — peak edge heap = one collector + one
   chunk — with bounded retry-then-fail on a transient (committed==0 while
   edges were collected).

   `:certified-files` names every file this pass PROVED indexed — see
   `batch-certified-files`. A file the pass never pulled (heap abort), whose
   parse errored, or whose embed silently returned nothing is absent from it,
   so a caller can withhold that file's freshness hash instead of certifying an
   index it never wrote.

   `:unlanded` counts the collected forms the embed returned no id for (a
   dropped or failed snippet upsert). It is the scan-level read-your-writes
   evidence: non-zero means the index is short of what this pass collected.

   Returns {:all-ids :collect-errors :certified-files :unlanded :edge-count
            :collected-edges :call-edges :proto-edges :macroexp-edges
            :edn-edges :schema-edges :edge-write-outcome :aborted? :aborted-at
            :heap-pct :n-batches}."
  [{:keys [pull-batch-fn embed-fn mem-check-fn throttle-fn
           set-phase-fn ids-xform-fn n-batches]
    :as deps}]
  (let [phaseA
        (loop [all-ids {} errors [] certified #{} unlanded 0
               form-name-failures [] prev nil idx 0]
          (if-let [batch (pull-batch-fn)]
            (let [batch-ids (or (embed-fn (:entries batch)) {})
                  ids'      (merge all-ids batch-ids)
                  errors'   (into errors (:errors batch))
                  certd'    (into certified (batch-certified-files batch batch-ids))
                  unl'      (+ unlanded (batch-unlanded batch batch-ids))
                  fn-fails' (into form-name-failures (:form-name-failures batch))
                  n         (inc idx)
                  chk       (mem-check-fn prev)
                  lvl       (:level chk)]
              (cond
                (mem-guard/should-abort? lvl)
                {:all-ids ids' :errors errors' :certified-files certd'
                 :unlanded unl' :form-name-failures fn-fails'
                 :aborted-at [n (or n-batches n)] :heap-pct (:heap-pct chk)}

                (= :soft lvl)
                (do (when throttle-fn (throttle-fn))
                    (recur ids' errors' certd' unl' fn-fails' (:snapshot chk) n))

                :else
                (recur ids' errors' certd' unl' fn-fails' (:snapshot chk) n)))
            {:all-ids all-ids :errors errors :certified-files certified
             :unlanded unlanded :form-name-failures form-name-failures
             :aborted-at nil :heap-pct 0}))
        all-ids  (:all-ids phaseA)
        edge-ids ((or ids-xform-fn identity) all-ids)]
    (when set-phase-fn (set-phase-fn :kg))
    (merge
     {:all-ids         all-ids
      :collect-errors  (:errors phaseA)
      :form-name-failures (:form-name-failures phaseA)
      :certified-files (:certified-files phaseA)
      :unlanded        (:unlanded phaseA)
      :aborted?        (some? (:aborted-at phaseA))
      :aborted-at      (:aborted-at phaseA)
      :heap-pct        (:heap-pct phaseA)
      :n-batches       (or n-batches 0)}
     (run-edge-write! edge-ids deps))))

(defn- run-edge-write!
  "Run the scan edge-write phase with bounded retry-then-fail on an INCOMPLETE
   write — either a total drop (committed==0 ∧ collected>0) or a partial
   (some chunks committed, some failed: chunks-err>0). Each attempt re-collects
   + stream-writes every edge family and DROPS it before the next —
   heap-preserving (peak = one family + one chunk, never concatenated) —
   re-resolving the transactor through write-edges-fn's own lazy thunk. Retries
   per edge-policy/decide with a bounded backoff (sleep-fn); on exhaustion
   returns the last pass + the classified outcome.

   The families walked here come from `capability/families`, which is ALSO what
   the scan result stamps itself with. A family this phase writes therefore
   cannot go undeclared, and a declared class cannot be one nothing writes.

   :chunks-err is summed across every family: a single failed chunk in any
   family makes the whole edge phase incomplete, which is what gates reconcile.

   deps: one collect-*-fn per `capability/families` entry + :write-edges-fn (as
     scan-project-core*), plus
     :transactor-present-fn (fn [] -> truthy?)  presence probe (DIP port).
     :sleep-fn              (fn [ms] -> _)       injected backoff. Optional.
     :max-attempts / :backoff-ms                 retry bounds. Optional.
   A family NOT marked :required? defaults to (constantly []) — a []-yielding
   family contributes 0 to every count, so absent families keep older callers
   byte-identical. A REQUIRED collector that is missing THROWS, rather than
   silently minting nothing.

   Returns {:edge-count :collected-edges :chunks-err :legacy-aggregate-ids
            :legacy-aggregate-locations :edge-write-outcome} plus one
   :<family> -> requested-count entry per `capability/families`."
  [edge-ids {:keys [write-edges-fn transactor-present-fn
                    sleep-fn max-attempts backoff-ms]
             :or   {transactor-present-fn (constantly true)
                    sleep-fn              (fn [_])
                    max-attempts          1
                    backoff-ms            250}
             :as   deps}]
  (let [c          (fn [r k] (long (or (k r) 0)))
        collector  (fn [{:keys [dep required?]}]
                     (if required?
                       (dep deps)
                       (or (dep deps) (constantly []))))
        write-once (fn []
                     (let [writes (reduce (fn [acc spec]
                                            (conj acc [(:family spec)
                                                       (write-edges-fn
                                                        ((collector spec) edge-ids))]))
                                          []
                                          capability/families)
                           rs     (mapv second writes)
                           total  (fn [k] (reduce + 0 (map #(c % k) rs)))]
                       (into
                        {:edge-count      (total :committed)
                         :collected-edges (total :requested)
                         :chunks-err      (total :chunks-err)
                         ;; Candidate ids are facts, not an effect. The root
                         ;; consumes them only after this whole phase is clean.
                         :legacy-aggregate-ids
                         (->> rs
                              (mapcat #(or (:legacy-aggregate-ids %) []))
                              distinct
                              sort
                              vec)
                         :legacy-aggregate-locations
                         (->> rs
                              (mapcat #(or (:legacy-aggregate-locations %) []))
                              distinct
                              (sort-by (juxt :to :relation :source-type :file :line))
                              vec)}
                        (map (fn [[family r]] [family (c r :requested)]))
                        writes)))]
    (loop [attempt 1]
      (let [pass    (write-once)
            outcome (edge-policy/classify
                     {:committed           (:edge-count pass)
                      :collected           (:collected-edges pass)
                      :chunks-err          (:chunks-err pass)
                      :transactor-present? (boolean (transactor-present-fn))
                      :attempts            attempt})]
        (if (:retry? (edge-policy/decide {:status       (:status outcome)
                                          :attempts     attempt
                                          :max-attempts max-attempts}))
          (do (sleep-fn (* (long backoff-ms) attempt)) (recur (inc attempt)))
          (assoc pass :edge-write-outcome outcome))))))
