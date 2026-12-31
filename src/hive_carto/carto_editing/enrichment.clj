;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.enrichment
  "KG edge enrichment for carto snippets.

   Batched edge resolution, neighbor-name lookup, staleness scoring,
   and per-snippet enrichment assembly. Extracted from interceptors.clj
   to isolate the enrichment concern from the interceptor machinery.

   All functions are pure given their inputs (pre-fetched edge maps),
   except resolve-names-bounded which calls the vectordb facade under
   a concurrency + timeout budget via hive-weave.parallel/bounded-pmap."
  (:require [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.config :as cfg]
            [hive-weave.parallel :as wp]
            [hive-carto.carto-editing.dedup :as dedup]))

(defn edge->neighbor
  "Extract neighbor ID from edge relative to current node."
  [edge current-id]
  (if (= (:kg-edge/from edge) current-id)
    (:kg-edge/to edge)
    (:kg-edge/from edge)))

(defn compute-staleness-score
  "Compute staleness score from Beta distribution parameters.
   score = alpha / (alpha + beta), where alpha = stale observations, beta = fresh.
   Higher score = more stale. Returns 0.0-1.0."
  [entry]
  (let [alpha (or (:staleness-alpha entry) 1)
        beta  (or (:staleness-beta entry) 1)]
    (double (/ alpha (+ alpha beta)))))

(defn- dedup-neighbor-rows
  "Collapse rows that share a neighbor :id into one, keeping the row with the
   greatest :confidence (and thus its resolved :name). Preserves first-appearance
   order of ids; a nil :confidence scores as 0. Ties keep the earliest row. Pure.
   Shares its dedup primitive with the edge-helpers path that backs the
   standalone callers/callees commands."
  [rows]
  (dedup/dedup-by-max-confidence :id :confidence rows))

(defn collect-edges-by-relation
  "Collect edges for a node grouped by relation type and direction using
   pre-fetched incoming/outgoing edge maps. Pure — no KG calls.

   name-lookup is a map {node-id -> qualified-name}; when empty or nil,
   edges are emitted with :id + :confidence only (:auto/:minimal mode).

   Each relation group is deduped per neighbor :id (max :confidence wins), so a
   neighbor reached by several overlay/occurrence edges surfaces once."
  [entry-id incoming-by-id outgoing-by-id name-lookup]
  (let [incoming   (or (get incoming-by-id entry-id) [])
        outgoing   (or (get outgoing-by-id entry-id) [])
        build-edge (fn [e]
                     (let [nid (edge->neighbor e entry-id)
                           base {:id nid :confidence (:kg-edge/confidence e)}]
                       (if-let [nm (get name-lookup nid)]
                         (assoc base :name nm)
                         base)))
        callers    (into [] (comp (filter #(= :depends-on (:kg-edge/relation %)))
                                  (map build-edge))
                         incoming)
        callees    (into [] (comp (filter #(= :depends-on (:kg-edge/relation %)))
                                  (map build-edge))
                         outgoing)
        implements (into [] (comp (filter #(= :implements (:kg-edge/relation %)))
                                  (map build-edge))
                         outgoing)]
    {:callers    (dedup-neighbor-rows callers)
     :callees    (dedup-neighbor-rows callees)
     :implements (dedup-neighbor-rows implements)}))

(defn collect-neighbor-ids
  "Walk pre-fetched edge maps and return the set of unique neighbor IDs across
   all snippets for depends-on + implements relations. Pure."
  [snippet-ids incoming-by-id outgoing-by-id]
  (let [relevant? #(or (= :depends-on (:kg-edge/relation %))
                       (= :implements (:kg-edge/relation %)))]
    (into #{}
          (mapcat (fn [sid]
                    (concat
                     (keep #(when (relevant? %) (edge->neighbor % sid))
                           (get incoming-by-id sid))
                     (keep #(when (relevant? %) (edge->neighbor % sid))
                           (get outgoing-by-id sid)))))
          snippet-ids)))

(defn resolve-names-bounded
  "Resolve neighbor IDs to qualified names in parallel with a concurrency +
   timeout budget. Returns {node-id -> qualified-name-or-id}. Nil/timeouts
   are filtered out so callers fall back to the raw node-id."
  [node-ids {:keys [concurrency timeout-ms]
             :or   {concurrency 4 timeout-ms 500}}]
  (let [ids (vec node-ids)]
    (if (empty? ids)
      {}
      (let [names (wp/bounded-pmap
                   {:concurrency concurrency :timeout-ms timeout-ms :fallback nil}
                   (fn [nid]
                     (when-let [entry (bridges/get-entry nid)]
                       (or (bridges/extract-tag "qn:" (:tags entry)) nid)))
                   ids)]
        (into {} (keep-indexed (fn [i nm] (when nm [(nth ids i) nm])) names))))))

(defn enrich-snippet
  "Enrich a single carto snippet with pre-fetched KG edge data and staleness.
   Pure given its inputs — no KG calls.

   - full-by-id: {node-id -> full entry map} for staleness (empty for :auto/:minimal)
   - mode: :auto | :full | :minimal"
  [snippet incoming-by-id outgoing-by-id name-lookup full-by-id mode]
  (let [entry-id (:id snippet)
        edges    (when entry-id
                   (collect-edges-by-relation entry-id incoming-by-id outgoing-by-id name-lookup))
        full     (when (and entry-id (= mode :full))
                   (get full-by-id entry-id))]
    (cond-> {:id      entry-id
             :qn      (bridges/extract-tag "qn:" (:tags snippet))
             :content (:content snippet)}
      edges (merge edges)
      full  (assoc :staleness-score (compute-staleness-score full)
                   :last-grounded   (:grounded-at full)))))

(defn build-enrichment
  "Assemble the full enrichment payload for a file's snippets. Batched +
   mode-aware: :auto / :minimal skip neighbor-name resolution and staleness
   entry lookup entirely; :full resolves names + staleness via bounded-pmap.

   Returns a map suitable for [:effects :carto-enrichment]."
  [file-path snippets mode stale?]
  (let [snippet-ids    (into [] (keep :id) snippets)
        incoming-by-id (bridges/batch-get-edges-to snippet-ids)
        outgoing-by-id (bridges/batch-get-edges-from snippet-ids)
        full-mode?     (= mode :full)
        pmap-opts      (cfg/pmap-opts)
        name-lookup    (if full-mode?
                         (let [neighbor-ids (collect-neighbor-ids
                                             snippet-ids incoming-by-id outgoing-by-id)]
                           (resolve-names-bounded neighbor-ids pmap-opts))
                         {})
        full-by-id     (if full-mode?
                         (let [names (wp/bounded-pmap
                                      (assoc pmap-opts :fallback nil)
                                      (fn [sid] [sid (bridges/get-entry sid)])
                                      snippet-ids)]
                           (into {} (filter second) names))
                         {})
        forms          (mapv #(enrich-snippet % incoming-by-id outgoing-by-id
                                              name-lookup full-by-id mode)
                             snippets)]
    {:file       file-path
     :forms      forms
     :mode       mode
     :stale?     (boolean stale?)
     :form-count (count forms)}))
