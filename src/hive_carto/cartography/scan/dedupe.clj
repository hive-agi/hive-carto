;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.dedupe
  "Scan dedupe pipeline: the testable batch-add-memory-entries core. Pure
   orchestration — all IO (lookup, index, hash, id-gen, tagging, emit) is
   injected via the deps map. No state."
  (:require [hive-dsl.result :as r]
            [hive-carto.cartography.scan.entry :as entry]
            [hive-spi.log.ports :as log]))

(declare index-misses! batch-add-memory-entries-core*)

(def ^:const default-index-attempts
  "Upsert attempts per miss before it is reported dropped: the first try plus
   one retry. A dropped upsert under embedding-backend load is usually
   transient (bounded-pmap timeout), so one retry recovers most of them
   without letting a dead store stall the scan."
  2)

(defn chunk-dropped
  "The entries of `chunk` that `report` says did NOT land. Pure.

   `report` is what index-fn returned for the chunk. Only a sequential report
   with one slot per entry is read positionally: a nil slot is a dropped
   upsert. Any other report (nil, a count, a legacy return value) carries no
   per-entry evidence and drops nothing, which keeps index-fns that predate
   the positional contract working unchanged."
  [chunk report]
  (if (and (sequential? report) (= (count report) (count chunk)))
    (into [] (keep (fn [[e id]] (when (nil? id) e))) (map vector chunk report))
    []))

(def no-vectors
  "Vector counts of nothing: :embedded made by the embedder, :reused taken
   from the store or the process cache, :failed entries it made none for."
  {:embedded 0 :reused 0 :failed 0})

(defn- index-chunk!
  "One chunk through `index-fn`, the entries it reports dropped tried again,
   `attempts` tries in all: {:dropped [entry ...] :vectors {...}}. The vector
   counts are index-fn's own (:hive-carto/vector-counts in the metadata of
   its answer): :embedded over all tries, :reused of the first one (a retry
   finds the vectors the first try made), :failed as the last one left it."
  [chunk index-fn attempts]
  (loop [pending (vec chunk) n 1 vectors nil]
    (let [report  (index-fn pending)
          counts  (merge no-vectors (:hive-carto/vector-counts (meta report)))
          vectors (if vectors
                    (-> vectors
                        (update :embedded + (:embedded counts))
                        (assoc :failed (:failed counts)))
                    counts)
          dropped (chunk-dropped pending report)]
      (if (and (seq dropped) (< n attempts))
        (recur dropped (inc n) vectors)
        {:dropped dropped :vectors vectors}))))

(defn index-misses!
  "Chunk misses and call index-fn per chunk, retrying the entries a chunk
   reports dropped (see `chunk-dropped`) up to `attempts` total tries.

   Chunks run SEQUENTIALLY on the calling thread: one chunk in flight per
   scan, so the embedder sees a bounded load and the concurrency inside a
   chunk is index-fn's own (the vectordb facade's bounded upsert pool).

   `progress` (optional) observes the chunk loop, so a long embed is
   attributable from outside the JVM: {:on-plan (fn [n-chunks])
   :on-chunk (fn [n-entries])}. :on-plan fires once before the first chunk;
   :on-chunk once per chunk after its last attempt (retries are not chunks).

   Returns {:chunks n :dropped [entry ...] :vectors {...}}: :dropped are the
   misses that never landed, so the caller can withhold their ids instead of
   claiming an index it never wrote; :vectors is where the misses' vectors
   came from (`no-vectors`), zeros when index-fn does not say."
  ([misses index-fn] (index-misses! misses index-fn default-index-attempts nil))
  ([misses index-fn attempts] (index-misses! misses index-fn attempts nil))
  ([misses index-fn attempts {:keys [on-plan on-chunk]}]
   (let [chunks  (filterv seq (partition-all entry/batch-chunk-size misses))
         _       (when on-plan (on-plan (count chunks)))
         results (mapv (fn [chunk]
                         (let [result (index-chunk! chunk index-fn attempts)]
                           (when on-chunk (on-chunk (count chunk)))
                           result))
                       chunks)]
     {:chunks  (count chunks)
      :dropped (into [] (mapcat :dropped) results)
      :vectors (apply merge-with + no-vectors (map :vectors results))})))

(defn split-entries
  "Partition `prepared` by `entry/split-by-delta` against the rows at their
   ids: read in one call of `find-existing-batch-fn` (fn [ids] -> rows) when
   given, else, or when that read throws, one `find-existing-fn` call per
   id. The partition also carries those rows as :existing (id -> row)."
  [prepared find-existing-fn find-existing-batch-fn _project-id]
  (let [ids      (mapv :id prepared)
        per-id   (fn [] (into {} (keep (fn [id] (when-let [row (find-existing-fn id)]
                                                  [id row])))
                              ids))
        batch    (when find-existing-batch-fn
                   (r/rescue nil
                     (into {} (map (juxt (comp str :id) identity))
                           (find-existing-batch-fn ids))))
        existing (or batch (per-id))]
    (assoc (entry/split-by-delta prepared existing) :existing existing)))

(defn move-entries!
  "Write the position of each `moved` entry through `update-positions-fn`
   (`entry/position-update` maps in, against the entry's row in `existing`,
   id -> row; positional results out). Returns {:landed [entry] :unmoved
   [entry]}: an entry is unmoved when its result is nil, or when no
   `update-positions-fn` is given, and then needs a full index write."
  ([moved update-positions-fn] (move-entries! moved update-positions-fn {}))
  ([moved update-positions-fn existing]
   (if (and update-positions-fn (seq moved))
     (let [results (vec (update-positions-fn
                         (mapv #(entry/position-update % (get existing (str (:id %)))) moved)))
           landed? (fn [i] (some? (get results i)))]
       {:landed  (into [] (keep-indexed (fn [i e] (when (landed? i) e))) moved)
        :unmoved (into [] (keep-indexed (fn [i e] (when-not (landed? i) e))) moved)})
     {:landed [] :unmoved (vec moved)})))

(defn- log-batch!
  "The log lines of one indexed batch: what was found and written, and where
   the vectors of the written entries came from."
  [project-id {:keys [hits moved misses]} {:keys [dropped vectors]}]
  (when (seq dropped)
    (log/warn "Batch dedupe:" (count dropped) "snippet upserts dropped after retry"
              "for" project-id))
  (log/info "Batch dedupe:"
            (count hits) "hits /" (count moved) "moved /" (count misses) "misses"
            "for" (+ (count hits) (count moved) (count misses)) "entries;"
            "vectors:" (:embedded vectors) "embedded /"
            (:reused vectors) "reused /" (:failed vectors) "failed"))

(defn batch-add-memory-entries-core*
  "Testable core for batch-add-memory-entries!. Returns {qname -> entry-id} on
   success (always populated), nil if any phase throws. Emits :carto/dedupe-stats
   exactly once on success. deps (all injected):
     :find-existing-fn (fn [id] -> existing-entry | nil)
     :find-existing-batch-fn (fn [ids] -> [existing-entry]) optional; one
                       round trip for the whole batch, rows matched by :id.
                       Wins over :find-existing-fn when given.
     :update-positions-fn (fn [[{:id :project-id :tags}]] -> [result-or-nil])
                       optional, positional; a metadata-only write that keeps
                       the row's content and embedding. When given, an entry
                       whose row differs only in `line:` tags (`entry/delta-class`
                       :moved) is written through it instead of index-fn; a
                       nil result sends that entry to index-fn after all.
     :index-fn         (fn [chunk-vec] -> any)   batch embed + upsert
     :hash-fn          (fn [content] -> hex)     nil disables the skip optimisation
     :gen-id-fn        (fn [qname project-id] -> id)   deterministic
     :scope-fn         (fn [tags project-id] -> tags')
     :emit-fn          (fn [event-type data] -> any)   nil => no event
     :progress         {:on-plan (fn [n-chunks]) :on-chunk (fn [n-entries])}
                       optional chunk-loop observer (see `index-misses!`)

   Read-your-writes: when index-fn reports per-entry ids positionally (a nil
   slot is a dropped upsert, see `chunk-dropped`), a miss that still has not
   landed after the retry is LEFT OUT of the returned map. The scan loop then
   withholds its file's freshness certificate and counts it unlanded, so a
   dropped upsert can no longer hide behind a :done scope. The stats event
   carries :dropped when any were dropped, and :moved when any were moved.

   The returned map carries metadata {::counts {:inserted N :updated N
   :moved N}}: the landed misses split by whether a row already existed at
   their canonical id (`entry/miss-counts`), and the entries moved by a
   position write. Hits are unchanged rows and count as none of these."
  [{:keys [find-existing-fn find-existing-batch-fn update-positions-fn index-fn
           hash-fn gen-id-fn scope-fn emit-fn progress]}
   entries-by-name project-id]
  (let [result
        (r/let-ok
          [prepared (r/try-effect
                      (entry/prepare-entries entries-by-name hash-fn
                                             gen-id-fn scope-fn project-id))
           parts    (r/try-effect
                      (split-entries prepared find-existing-fn
                                     find-existing-batch-fn project-id))
           moved    (r/try-effect
                      (move-entries! (:moved parts) update-positions-fn (:existing parts)))
           parts    (r/ok (-> parts
                              (assoc :moved (:landed moved))
                              (update :misses into (:unmoved moved))
                              (update :stale into (map :_qname (:unmoved moved)))))
           indexed  (r/try-effect
                      (index-misses! (:misses parts) index-fn
                                     default-index-attempts progress))
           merged   (r/try-effect
                      (apply dissoc
                             (entry/merge-hit-miss-ids (concat (:hits parts) (:moved parts))
                                                       (:misses parts))
                             (map :_qname (:dropped indexed))))]
          (let [dropped (count (:dropped indexed))
                n-moved (count (:moved parts))
                counts  (assoc (entry/miss-counts parts (mapv :_qname (:dropped indexed)))
                               :moved n-moved)]
            (when emit-fn
              (emit-fn :carto/dedupe-stats
                       (cond-> {:hits   (count (:hits parts))
                                :misses (count (:misses parts))}
                         (pos? n-moved) (assoc :moved n-moved)
                         (pos? dropped) (assoc :dropped dropped))))
            (log-batch! project-id parts indexed)
            (r/ok (vary-meta merged assoc ::counts counts))))]
    (if (r/ok? result)
      (:ok result)
      (do (log/error "batch-add-memory-entries-core* failed:" result)
          nil))))
