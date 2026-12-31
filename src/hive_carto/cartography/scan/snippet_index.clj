;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.snippet-index
  "Snippet-index codec + bulk qn->entry-id resolver for the scan pipeline.
   Pure: the resolver is parameterised on an injected query-fn. No state.
   Public: resolve-existing-snippet-ids* used by scan."
  (:require [clojure.string :as str]))

(declare qn->ns entry-qn build-ns-qn-index)

(def ^:private ^:const bulk-ns-query-limit
  "Upper bound on entries fetched per namespace. Large enough to cover any
   realistic single-namespace form count, since carto snippets are per-form."
  10000)

(defn ns-query
  "The NARROW query-fn request for one namespace: its carto rows
   (tags [carto ns:<ns>], at most `bulk-ns-query-limit`), projected to id and
   tags, the only fields the qn index reads."
  [ns-name project-id]
  {:tags          ["carto" (str "ns:" ns-name)]
   :limit         bulk-ns-query-limit
   :output-fields ["id" "tags"]
   :project-id    project-id})

(defn qn->ns
  "Extract the namespace portion of a qualified-name (\"ns/name\")."
  [qn]
  (when-let [idx (str/last-index-of qn "/")]
    (subs qn 0 idx)))

(defn entry-qn
  "Extract the qn: tag payload from an entry's :tags, or nil."
  [entry]
  (some (fn [t]
          (when (and (string? t) (str/starts-with? t "qn:"))
            (subs t 3)))
        (:tags entry)))

(defn build-ns-qn-index
  "Build {qn→entry-id} from a seq of entries (single pass)."
  [entries]
  (persistent!
    (reduce
      (fn [acc entry]
        (if-let [qn (entry-qn entry)]
          (assoc! acc qn (:id entry))
          acc))
      (transient {})
      entries)))

(defn resolve-existing-snippet-ids*
  "Bulk qn→entry-id resolver, parameterised on the query-fn.

   query-fn   — (fn [{:keys [tags project-id limit output-fields]}] -> seq-of-entries).
                Must honour the :tags conjunctive filter.
   qn-set     — collection of qualified names (\"ns/name\").
   project-id — scope passed through to query-fn.
   opts       — {:fan-out (fn [f coll] -> results in coll order)}: how the
                per-namespace queries run. Default `mapv` (sequential); the
                scan passes a gated bounded-pmap, so the K queries overlap and
                the pass waits about one round trip, not K.

   Issues exactly one NARROW query-fn call per distinct namespace in qn-set
   (`ns-query`: tags [carto ns:<ns>], projected to id and tags), builds a
   qn→id index in one pass per answer, and assembles the final {qn→entry-id}
   map. Unresolvable qns are absent from the result; a namespace whose query
   failed (nil) resolves nothing."
  ([query-fn qn-set project-id]
   (resolve-existing-snippet-ids* query-fn qn-set project-id {}))
  ([query-fn qn-set project-id {:keys [fan-out] :or {fan-out mapv}}]
   (let [by-ns   (dissoc (group-by qn->ns qn-set) nil) ;; unqualified names skip
         nss     (vec (keys by-ns))
         indexes (fan-out (fn [ns-name]
                            (build-ns-qn-index (query-fn (ns-query ns-name project-id))))
                          nss)]
     (reduce (fn [acc [ns-name index]]
               (reduce (fn [a qn]
                         (if-let [eid (get index qn)]
                           (assoc a qn eid)
                           a))
                       acc
                       (get by-ns ns-name)))
             {}
             (map vector nss indexes)))))
