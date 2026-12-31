;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.semantic-grep
  "Semantic structural grep over carto snippets via the :carto vector backend.

   Complements `structural-grep` (regex on form names — user-facing only)
   with embedding-based
   ranking: take a natural-language query, return the top-K carto snippets
   whose embedded form signature is semantically closest, projected into the
   structural-grep hit shape (qn / form-type / ns / visibility / score).

   CPPB layering:
     Collect  → `collect-similar` (lazy requiring-resolve to carto_facade)
     Promote  → `entry->hit` (pure: chroma entry → hit map)
     Pipeline → `semantic-grep` (collect → project → filter → cap)
     Boundary → `handlers.semantic_grep/handle-semantic-grep`

   Lazy backend resolution (requiring-resolve) keeps hive-knowledge free of
   compile-time hive-mcp coupling — matches the convention used in scan.clj
   for `inject-project-scope`."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.repository.granular :as gran]
            [hive-carto.cartography.scope :as cscope]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.worktree.file-mask :as file-mask]
            [hive-carto.cartography.retrieval.planner :as planner]
            [hive-carto.cartography.query-embed :as qembed]))

;; =============================================================================
;; Tag parsing — pure helpers
;; =============================================================================

(defn extract-tag-value
  "Pull the value of a `<prefix>:<value>` tag out of a tag list.

   Carto snippet tags: [\"carto\" \"ns:<ns>\" \"form:<type>\" \"vis:<v>\" \"qn:<qn>\"].
   Returns nil if the prefix is not present."
  [tags prefix]
  (let [pre (str prefix ":")]
    (some (fn [t]
            (when (and (string? t) (str/starts-with? t pre))
              (subs t (count pre))))
          tags)))

(defn parse-carto-tags
  "Pure: tag list → {:ns :form-type :visibility :qn :file :line}.

   Missing fields stay nil — downstream filters tolerate nil to mean
   match-all. `:line` is an int, nil when absent or unparseable."
  [tags]
  {:ns         (extract-tag-value tags "ns")
   :form-type  (extract-tag-value tags "form")
   :visibility (extract-tag-value tags "vis")
   :qn         (extract-tag-value tags "qn")
   :file       (extract-tag-value tags "file")
   :line       (some-> (extract-tag-value tags "line") parse-long)})

;; =============================================================================
;; Promote — entry → hit projection (pure)
;; =============================================================================

(defn entry->hit
  "Project a NORMALIZED similarity row (granular/normalize-semantic output)
   into the structural-grep hit shape.

   Input  (normalized row):
     {:entry-id str :score num :qn str :content str :tags [str]? :opaque? bool}
   Output (hit):
     {:qn :ns :name :form-type :visibility :score :preview :id [:file :line]}

   ns/form-type/visibility/file/line come from the carto `:tags` when present;
   :qn prefers the tag-derived qn, else the row's :qn. :score is the similarity
   already computed by normalize-semantic (1.0 - cosine distance, floored at 0).
   `:file` and `:line` locate the hit; each is ABSENT, never nil, when the row
   carries no such tag, so the pinned row shape does not widen."
  [{:keys [entry-id score qn content tags]}]
  (let [{tns :ns tft :form-type tvis :visibility tqn :qn
         tfile :file tline :line} (parse-carto-tags tags)
        qn*       (or tqn qn)
        bare-name (when qn*
                    (let [slash (str/last-index-of qn* "/")]
                      (when slash (subs qn* (inc slash)))))
        preview   (when content
                    (->> (str/split-lines content)
                         (take 3)
                         (str/join "\n")))]
    (cond-> {:qn         qn*
             :ns         tns
             :name       bare-name
             :form-type  tft
             :visibility tvis
             :score      score
             :preview    preview
             :id         entry-id}
      tfile (assoc :file tfile)
      tline (assoc :line tline))))

;; =============================================================================
;; Secondary filters — pure post-rank narrowing
;; =============================================================================

(defn- name-pattern->pred
  "Compile a string into a substring predicate over carto tag values.
   Lane B is internal: regex matching is intentionally not supported —
   substring is sufficient for the common ns-prefix filter, and
   external users hit the regex-aware `structural-grep` instead."
  [pattern]
  (cond
    (nil? pattern)    (constantly true)
    (string? pattern) (fn [s] (boolean (and s (str/includes? s pattern))))
    :else             (constantly false)))

(defn apply-secondary-filters
  "Pure: narrow a hit seq by ns-pattern / form-type / visibility.

   Filters compose via AND. Nil filters are no-ops. An initial `=` in
   ns-pattern opts into exact literal namespace equality; otherwise the
   original substring filter is preserved.

   Arg order is `[filters hits]` so the fn composes naturally inside ->>
   threading where the data flows through as the last argument."
  [{:keys [ns-pattern form-type visibility]} hits]
  (let [ns-pred  (if (and (string? ns-pattern)
                          (str/starts-with? ns-pattern "="))
                   #(= % (subs ns-pattern 1))
                   (name-pattern->pred ns-pattern))
        ft       (when form-type (str/lower-case (name form-type)))
        vis      (when visibility (str/lower-case (name visibility)))]
    (->> hits
         (filter (fn [{ns* :ns ft* :form-type vis* :visibility}]
                   (and (ns-pred ns*)
                        (or (nil? ft)  (= ft  (some-> ft*  str/lower-case)))
                        (or (nil? vis) (= vis (some-> vis* str/lower-case)))))))))

;; =============================================================================
;; Collect — lazy backend boundary leaf
;; =============================================================================

(defn carto-search-fn
  "Lazy resolution of hive-carto.cartography.vectordb-facade/search-similar.

   Returns nil when the facade is not on the classpath (test envs that
   don't pull in hive-mcp); callers degrade to empty results.

   Public as the injection seam for `collect-similar`'s error contract test."
  []
  (r/rescue nil (requiring-resolve 'hive-carto.cartography.vectordb-facade/search-similar)))

(defn backend-failure
  "Pure: a Throwable from the vector backend -> a typed `r/err`.

   The category is the ex-data :error the facade threw when that is a keyword
   (`:carto/vector-store-unresponsive` on a missed deadline), else
   `:carto/backend-search-failed`; a message or a map under :error is never
   adopted as a category. The err carries `:vector-skipped? true`, as does a
   failure the store reports as an envelope (see `backend-error`): the vector
   leg contributed nothing, and the caller must be able to say so instead of
   presenting the remaining legs as the whole answer."
  [t query scope]
  (let [category (:error (ex-data t))]
    (r/err (if (keyword? category) category :carto/backend-search-failed)
           {:query           query
            :scope           scope
            :cause           (ex-message t)
            :vector-skipped? true})))

(defn collect-similar
  "Effectful leaf: ask the carto vector backend for the top-K snippets
   most semantically similar to `query`.

   `over-fetch` widens the request beyond the user-visible cap so secondary
   filters (form-type, ns-pattern, visibility) have headroom. Default 4×.

   `embedding`, when given, is the query's vector, embedded once for the
   whole request (`query-embed`): the store searches with it instead of
   embedding `query` again.

   Returns the RAW facade result (a bare seq of entries OR a
   {:success? :count :results [...]} envelope) — decoding is the pure layer's
   job (granular/normalize-semantic). For a WORKTREE scope the rows a parent
   holds for a file the worktree owns are dropped first
   (`file-mask/mask-scope-result`), so a form the worktree deleted cannot rank.

   A MISSING backend (facade not on the classpath — slim test envs) still
   degrades to []. A backend that ERRORS does not: it returns
   `(r/err :carto/backend-search-failed …)`. The former blanket
   `(r/rescue [] …)` turned every backend failure into 'no matches'.
   A backend that misses its deadline keeps its own category,
   `:carto/vector-store-unresponsive` (see `backend-failure`)."
  [{:keys [query scope limit over-fetch embedding]
    :or   {limit 25 over-fetch 4}}]
  (if-let [search! (carto-search-fn)]
    (try
      (file-mask/mask-scope-result
       scope
       (apply search! query
              :limit       (* limit over-fetch)
              ;; alias-set bucket, not the raw scope — a path-form scope
              ;; must match project-id-tagged snippets and vice-versa
              ;;. nil -> cross-project.
              :project-ids (:scopes (cscope/resolve-scope scope))
              (when (seq embedding) [:embedding embedding])))
      (catch Throwable t
        (backend-failure t query scope)))
    []))

;; =============================================================================
;; Pipeline — Collect → Promote → Filter → Cap
;; =============================================================================

(defn- above-floor?
  "Pure: does `hit` clear the relevance floor `min-score`? No floor, or a hit
   whose score is not a number (nothing to judge), always clears."
  [min-score {:keys [score]}]
  (or (not (number? min-score))
      (not (number? score))
      (>= (double score) (double min-score))))

(defn rows->hits
  "Pure tail: normalized similarity rows → projected, filtered, capped hits.

   Drops rows without a resolvable qn (opaque scored points / untagged rows) —
   these read as 'no structural hit', NOT as an error — and rows the path
   codec marked unanchored (their stored file exists nowhere on this host).
   `:min-score`, when a number, is a relevance floor: hits scoring below it
   are dropped before the cap, so the over-fetch backfills them.
   `:limit` defaults 25."
  [{:keys [limit min-score] :or {limit 25} :as params} rows]
  (->> rows
       (remove #(anchor/unanchored? (:tags %)))
       (mapv entry->hit)
       (filter :qn)
       (filter #(above-floor? min-score %))
       (apply-secondary-filters params)
       (take limit)
       vec))

(defn- backend-error
  "Pure: is this raw facade result an error rather than a result set?

   Two shapes count: a hive-dsl `r/err` (thrown-and-typed by collect-similar)
   and a store envelope that reports failure (`{:success? false :error …}` —
   e.g. :qdrant/no-embedder). Both are `r/err?` by construction, since an err
   is just a map carrying :error. Either way the err carries
   `:vector-skipped? true`, so a direct caller reads both failure paths alike."
  [raw]
  (when (and (map? raw)
             (or (r/err? raw)
                 (false? (:success? raw))))
    (r/err (or (:error raw) :carto/backend-search-failed)
           (assoc (dissoc raw :error :ok) :vector-skipped? true))))

(defn project-facade-result
  "Pure: raw facade result → hits, or a typed error.

   Reuses `granular/normalize-semantic` to unwrap the {:success? :count :results}
   envelope and degrade opaque scored points BEFORE projecting.

   The silent-zero is closed here: when the
   backend returned rows but NOT ONE of them carries a :qn, that is a backend
   contract violation (undecoded scored points), not 'no matches'. `rows->hits`
   would drop them all via `(filter :qn)` and report [] — indistinguishable from
   an honest miss. Return `:carto/opaque-backend-rows` instead. A MIXED set
   (some rows with :qn) still filters normally."
  [params raw]
  (or (backend-error raw)
      (let [rows (gran/normalize-semantic raw)
            hits (rows->hits params rows)]
        (if (and (seq rows)
                 (empty? hits)
                 (every? #(nil? (:qn %)) rows))
          (r/err :carto/opaque-backend-rows
                 {:n       (count rows)
                  :backend :carto
                  :hint    "vector store returned rows with no :qn (undecoded points?)"})
          hits))))

(defn plan-params
  "Pure: params with the retrieval planner's decisions applied.

   `planner/plan-request` shapes the query text for the default embedder
   profile (strips an instruct wrapper, expands a bare symbol) and names a
   per-kind relevance floor. The shaped text goes to the backend as
   `:embed-query`; the floor becomes `:min-score` unless the caller already
   set one. `:query` keeps the caller's text."
  [{:keys [query limit] :as params}]
  (let [plan (planner/plan-request {:text query :limit limit})]
    (cond-> (assoc params :embed-query (:shaped-text plan))
      (not (contains? params :min-score)) (assoc :min-score (:threshold plan)))))

(defn semantic-grep
  "End-to-end pipeline: query → ranked + filtered hits.

   Params:
     :query       (required) natural-language search string
     :scope       project-id (default nil → caller's resolved scope)
     :limit       max hits returned (default 25)
     :ns-pattern  substring filter on namespace (string); `=namespace` is exact
     :form-type   keyword/string — :defn :defmacro etc.
     :visibility  \"public\" | \"private\"
     :min-score   relevance floor (default: the planner's per-kind threshold)
     :vectors     {shaped-text vector} already embedded for this request
                  (`query-embed/vectors`); a multi-scope caller embeds each
                  distinct query once and hands the map to every scope

   The query is planned first (`plan-params`): the backend searches with the
   vector of the shaped text, taken from :vectors, else embedded here once
   (`query-embed/vectors`, cached by text hash), else embedded by the store
   itself. Hits below the floor are dropped.

   Returns a vec of hit maps (see `entry->hit`) — possibly empty when the
   backend genuinely has no match — or an `r/err` when the backend failed or
   answered with rows the pipeline cannot read. Empty vec on blank query /
   absent backend."
  [{:keys [query vectors] :as params}]
  (if (str/blank? query)
    []
    (let [planned (plan-params (dissoc params :vectors))
          shaped  (:embed-query planned)
          ;; A caller that passed :vectors already tried to embed; on a miss
          ;; the store embeds, so a failed embedder is not asked twice.
          vec*    (if (contains? params :vectors)
                    (get vectors shaped)
                    (when (carto-search-fn)
                      (get (qembed/vectors [shaped]) shaped)))]
      (project-facade-result planned
                             (collect-similar (cond-> (assoc planned :query shaped)
                                                (seq vec*) (assoc :embedding vec*)))))))
