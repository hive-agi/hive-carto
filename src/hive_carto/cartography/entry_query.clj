;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.entry-query
  "The ONE tag-query over the `:carto` slot.

   Four namespaces had their own `query-memory`, and their differences are
   OPTIONS rather than competing implementations — each was chosen for a
   reason that still holds:

     scope strategy   single project-id · a scope BUCKET fanned out · a
                      multi-scope `:project-ids` OR-filter
     content          omitted by default; a caller that reads `:content`
                      opts in. `read.resolve` queries by qn and hydrates
                      only the selected row; its namespace fallback reads
                      just the fields needed to select and mask candidates
     empty answer     `[]` for callers that fold, `nil` for one that
                      distinguishes no-hits from no-store

   A LEAF, like `hive-carto.resolve`: it reaches the facade through
   late binding rather than a require, because every one of the four call
   sites did so deliberately — the facade pulls in the store, and these
   namespaces are on the paths that must load without one.

   Routing through `vectordb-facade/query-entries` is not incidental. Carto
   snippets are written to the `:carto` store; querying the DEFAULT memory
   slot silently under-returns, matching only unrelated provenance entries
   that happen to share an `ns:` tag."
  (:require [clojure.string :as str]
            [hive-carto.resolve :as lazy]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.worktree :as wt]))

(def facade-sym
  "The single spelling of the facade entry point, so a rename has one site."
  'hive-carto.cartography.vectordb-facade/query-entries)

(defn clean-scopes
  "Scope spellings -> a deduped vector of non-blank strings. Pure."
  [scopes]
  (when (sequential? scopes)
    (into [] (comp (filter string?) (map str/trim) (remove str/blank?) (distinct))
          scopes)))

(defn- scope-opts
  "Choose the scope predicate. `:project-ids` beats `:project-id`; an empty
   or absent `:project-ids` degrades to the single-scope filter rather than
   querying every project."
  [project-id project-ids]
  (let [pids (clean-scopes project-ids)]
    (cond
      (seq pids) {:project-ids pids}
      project-id {:project-id project-id}
      :else      {})))

(defn- file-tag? [t] (and (string? t) (str/starts-with? t "file:")))

(defn bucket-rows
  "ONE query over every spelling in `buckets` (a `:project-ids` OR-filter),
   ordered as the per-spelling fan-out would order it: rows of an earlier
   bucket first, store order within a bucket, deduped, truncated to `limit`.
   Each bucket may still contribute up to `limit` rows, as in the fan-out.
   A projection keeps `:project-id`, which the ordering reads. `qfn` is the
   facade fn, `base` its query map. Effects only through `qfn`."
  [qfn base buckets limit]
  (let [rank (zipmap buckets (range))
        rows (qfn (cond-> (assoc base
                                 :project-ids buckets
                                 :limit (if (= :all limit) :all (* limit (count buckets))))
                    (seq (:output-fields base)) (update :output-fields conj :project-id)))]
    (into [] (cond-> (distinct) (not= :all limit) (comp (take limit)))
          (sort-by #(get rank (:project-id %) (count buckets)) rows))))

(defn query-entries
  "Tag query over the `:carto` slot. Answers a seq of entries, or `:on-error`'s
   value when there are none.

   opts:
     :project-id        single-scope filter
     :project-ids       multi-scope OR-filter; wins over :project-id
     :scopes            scope spellings to read, results in spelling order,
                        deduped and truncated to :limit. A snippet answers
                        only to the spelling it was indexed under, so a
                        single-spelling query silently drops entries stored
                        under an equivalent one. Wins over both above. Read
                        in ONE `:project-ids` query (`bucket-rows`); a query
                        with a `file:` tag fans out one query per spelling,
                        because its tag variants depend on that spelling's root.
     :limit             default 200; :all reads every matching row, page by
                        page where the store can page (`vectordb-paging`)
     :output-fields     entry-key names to read; omitted = the store's
                        default payload. Read only what you use
     :include-content?  default false — the facade's own default; true costs
                        the payload on every row returned
     :on-error          value for an UNREACHABLE or THROWING facade:
                        :nil (default) -> nil · :empty -> []
     :query-fn          injected facade fn; late-bound when absent

   EMPTY and FAILED are different answers and must stay so. A query that ran
   and matched nothing is always `[]`; only an unreachable or throwing facade
   yields `:on-error`'s value. Collapsing the two is how \"the store is down\"
   becomes indistinguishable from \"this namespace has no forms\"."
  [tags {:keys [project-id project-ids scopes limit include-content? output-fields
                on-error query-fn]
         :or   {limit 200 include-content? false on-error :nil}}]
  (let [miss (if (= :empty on-error) [] nil)
        ;; The Var itself, undereferenced: it is IFn, and calling THROUGH it
        ;; keeps a facade reload visible instead of freezing the fn object.
        qfn  (or query-fn (lazy/try-resolve facade-sym))]
    (if-not qfn
      miss
      (try
        (let [base    (cond-> {:tags (vec tags) :limit limit}
                        include-content?    (assoc :include-content? true)
                        (seq output-fields) (assoc :output-fields (vec output-fields)))
              buckets (clean-scopes scopes)
              rows    (cond
                        (and (next buckets) (not-any? file-tag? tags))
                        (bucket-rows qfn base buckets limit)

                        (seq buckets)
                        (into [] (cond-> (comp (mapcat (fn [scope]
                                                         (qfn (assoc base :project-id scope))))
                                               (distinct))
                                   (not= :all limit) (comp (take limit)))
                              buckets)

                        :else
                        (qfn (merge base (scope-opts project-id project-ids))))]
          ;; A query that RAN and matched nothing is [], never :on-error's
          ;; value — that one is reserved for "the facade did not answer".
          (or (seq rows) []))
        (catch Exception e
          (log/debug "carto entry-query failed:" (ex-message e))
          miss)))))

(defn inherited-rows
  "The rows `tags` match for canonical scope `pid`, AS STORED and WITH
   content, honouring a worktree's inheritance: a worktree scope id
   (`<parent>@<branch>`) reads its OWN rows first and its parent's after,
   through the ordered `:scopes` fan-out, so a declaration the worktree left
   alone still answers.

   No universe mask is applied: the readers that LOCATE a scope from its own
   rows (`query/indexed-file-paths`), and the staleness input, which masks and
   reports foreign rows itself, need the index as it is. `opts` are
   `query-entries` options (`:limit`, `:query-fn`, ...)."
  [tags pid opts]
  (let [parent (wt/parent-of pid)]
    (query-entries tags (cond-> (merge {:project-id pid :include-content? true} opts)
                          (not= parent pid) (assoc :scopes [pid parent])))))
