;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.multi-search
  "Multi-scope, multi-modal carto search — first-class CROSS-PROJECT search.

   Replaces ad-hoc `rg -rn \"...\" projA/src projB/src` sweeps with a single
   structural + semantic + KG-aware query that fans out across many scopes,
   merges, and ranks. Where the single-scope ops each speak ONE query model
   against ONE scope, this op unifies all three models over N scopes.

   Three query models, auto-selected from the params present (or forced via
   `:modes`):
     :tag        — `cq/carto-search` over `:scopes` (Qdrant `project-id IN`).
                   Filters: ns-pattern / name-pattern / form-type /
                   visibility / lang. ONE multi-scope round-trip.
     :semantic   — `sg/semantic-grep` per-scope (embedding similarity).
                   Cosine scores are comparable across scopes, so per-scope
                   top-K + global re-rank is sound.
     :structural — `structural-search/search-files` over scope->dirs (AST
                   pattern match; no KG / embedding needed).

   CPPB layering
   -------------
     Collect  → injectable collector fns (`default-collectors`): live cq / sg
                / structural-search + a late-bound project-tree dir resolver
                (zero compile-time hive-mcp coupling on the resolver).
     Promote  → pure `*->hit` normalizers, `merge-hits` (dedupe + source
                union), `score-hit` (weighted composite), `merge-and-rank`.
     Pipeline → `multi-search`: resolve scopes → derive modes → per-mode /
                per-scope Collect with rescue isolation → merge → optional
                KG rank-enrich → score → rank → cap.
     Boundary → `handlers.multi-search/handle-multi-search`.

   Per-mode / per-scope error isolation: a single failing mode or scope is
   recorded in `:errors` and contributes no hits — it never aborts the batch."
  (:require [hive-carto.resolve :as lazy]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.semantic-grep :as sg]
            [hive-carto.cartography.structural-search :as ss]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.search-degraded :as search-degraded]
            [hive-carto.cartography.retrieval.planner :as planner]
            [malli.core :as m]
            [hive-carto.cartography.query-embed :as qembed]
            [hive-weave.parallel :as wp])
  (:import [java.io File]))

;; =============================================================================
;; Promote — canonical MultiHit normalizers (pure)
;;
;; A MultiHit is the unified shape every query model projects into:
;;   {:qn :ns :name :file :line :form-type :visibility :scope
;;    :sources #{:tag :embedding :structural}
;;    :embedding-score double-or-nil :preview :match-str :bindings
;;    :caller-count int-or-nil   ;; filled only when :kg-rank? is on
;;    :score double}             ;; filled by rank-merged
;; =============================================================================

(defn ns-of
  "Namespace portion of a qualified name (`foo.bar/baz` -> `foo.bar`), or nil."
  [qn]
  (when (and (string? qn) (str/includes? qn "/"))
    (subs qn 0 (str/last-index-of qn "/"))))

(defn name-of
  "Bare-name portion of a qualified name (`foo.bar/baz` -> `baz`), or nil."
  [qn]
  (when (and (string? qn) (str/includes? qn "/"))
    (subs qn (inc (str/last-index-of qn "/")))))

(defn tag-row->hit
  "carto-search row {:qn :file :line :type :visibility :scope} -> MultiHit."
  [scope row]
  {:qn              (:qn row)
   :ns              (ns-of (:qn row))
   :name            (name-of (:qn row))
   :file            (:file row)
   :line            (:line row)
   :form-type       (:type row)
   :visibility      (:visibility row)
   :scope           (or (:scope row) scope)
   :sources         #{:tag}
   :embedding-score nil
   :preview         nil
   :match-str       nil
   :bindings        nil})

(defn semantic-hit->hit
  "semantic-grep hit {:qn :ns :name :form-type :visibility :score :preview
   :file :line} -> MultiHit. `:score` becomes `:embedding-score` (cosine
   similarity); `:file`/`:line` come from the row's own tags."
  [scope hit]
  {:qn              (:qn hit)
   :ns              (:ns hit)
   :name            (:name hit)
   :file            (:file hit)
   :line            (:line hit)
   :form-type       (:form-type hit)
   :visibility      (:visibility hit)
   :scope           scope
   :sources         #{:embedding}
   :embedding-score (:score hit)
   :preview         (:preview hit)
   :match-str       nil
   :bindings        nil})

(defn structural-hit->hit
  "structural-search hit {:file :line :col :match-str :bindings} -> MultiHit.
   Raw AST hits have no qn — dedupe falls back to [scope file line]."
  [scope hit]
  {:qn              nil
   :ns              nil
   :name            nil
   :file            (:file hit)
   :line            (:line hit)
   :form-type       nil
   :visibility      nil
   :scope           scope
   :sources         #{:structural}
   :embedding-score nil
   :preview         nil
   :match-str       (:match-str hit)
   :bindings        (:bindings hit)})

;; =============================================================================
;; Promote — merge (pure)
;; =============================================================================

(defn hit-key
  "Dedupe key for a MultiHit. Prefer [:qn scope qn] when a qn is present so
   the SAME form found via different query models collapses into one row;
   else [:loc scope file line] for raw structural pattern hits."
  [{:keys [scope qn file line]}]
  (if (and (string? qn) (not (str/blank? qn)))
    [:qn scope qn]
    [:loc scope file line]))

(def ^:private scalar-keys
  [:qn :ns :name :file :line :form-type :visibility :preview :match-str :bindings])

(defn merge-two
  "Combine two MultiHits sharing a hit-key: union :sources, keep the max
   :embedding-score, OR :exact-name?, and fill each nil scalar field on `a`
   from `b`. Pure; the result's score does not depend on argument order."
  [a b]
  (let [scores (keep :embedding-score [a b])
        exact? (or (:exact-name? a) (:exact-name? b))]
    (cond-> (reduce (fn [acc k]
                      (if (and (nil? (get acc k)) (some? (get b k)))
                        (assoc acc k (get b k))
                        acc))
                    (-> a
                        (update :sources into (:sources b))
                        (assoc :embedding-score (when (seq scores) (apply max scores))))
                    scalar-keys)
      exact? (assoc :exact-name? true))))

(defn merge-hits
  "Reduce a seq of MultiHits into a deduped vec keyed by `hit-key`. Insertion
   order is preserved (stable across runs). Pure."
  [hits]
  (->> hits
       (reduce (fn [acc h]
                 (let [k (hit-key h)]
                   (if-let [prev (get acc k)]
                     (assoc acc k (merge-two prev h))
                     (assoc acc k h))))
               (array-map))
       vals
       vec))

;; =============================================================================
;; Promote — scoring + ranking (pure)
;; =============================================================================

(def default-weights
  "Composite-score weights. embedding similarity dominates; tag + structural
   are flat presence signals; KG relevance (caller-count) is a centrality
   bonus; each ADDITIONAL matching source adds a multi-signal bonus so a hit
   confirmed by two models outranks a single-model hit of equal base."
  {:embedding 0.5 :tag 0.25 :structural 0.25 :kg 0.2 :multi-source 0.15
   ;; CARTO-SEARCH-EXACT: a hit whose short name EQUALS an identifier-shaped
   ;; query (stamped :exact-name? by `mark-exact-names`) outranks every
   ;; embedding-only neighbour, whose score tops out at :embedding.
   :exact-name 0.5})

(def ^:private kg-norm
  "Caller-count saturation point — at/above this, KG relevance maxes at 1.0."
  20.0)

(defn score-hit
  "Composite relevance score for a (merged) MultiHit. Pure. Weights default
   to `default-weights`; callers may override a subset. A hit stamped
   :exact-name? (its name equals an identifier-shaped query) adds :exact-name."
  ([hit] (score-hit hit nil))
  ([{:keys [sources embedding-score caller-count exact-name?]} weights]
   (let [w     (merge default-weights weights)
         srcs  (or sources #{})
         emb   (or embedding-score 0.0)
         kg    (when caller-count (min 1.0 (/ (double caller-count) kg-norm)))
         base  (cond-> 0.0
                 (contains? srcs :embedding)  (+ (* (:embedding w) emb))
                 (contains? srcs :tag)        (+ (:tag w))
                 (contains? srcs :structural) (+ (:structural w))
                 kg                           (+ (* (:kg w) kg))
                 exact-name?                  (+ (:exact-name w)))
         bonus (* (:multi-source w) (max 0 (dec (count srcs))))]
     (+ base bonus))))

(defn rank-merged
  "Pure: score ALREADY-merged hits, sort by score DESC with a deterministic
   tiebreak on (scope, qn-or-file), and cap at `limit` (default 50)."
  [merged weights limit]
  (->> merged
       (mapv (fn [h] (assoc h :score (score-hit h weights))))
       (sort-by (juxt (comp - :score)
                      (comp str :scope)
                      (fn [h] (str (or (:qn h) (:file h))))))
       (take (or limit 50))
       vec))

(defn merge-and-rank
  "Pure end-to-end core: merge a seq of MultiHits (dedupe + source union),
   score each, rank desc, cap. This is the seam the trifecta pins.

   Input:  {:hits [MultiHit ...] :weights {..}? :limit int?}
   Output: vec of ranked MultiHits, each carrying a numeric :score."
  [{:keys [hits weights limit]}]
  (rank-merged (merge-hits (or hits [])) weights limit))

;; =============================================================================
;; Collect — scope resolution + injectable collector leaves (effectful)
;; =============================================================================

(def ^:private try-resolve #'lazy/try-resolve)

(defn resolve-scope-dir
  "Resolve a scope (project-id OR absolute path) to an absolute directory
   string, or nil. Abs-path scopes that exist pass through; project-ids go
   through the late-bound project-tree interface so this ns keeps zero
   compile-time coupling to hive-mcp (mirrors handlers.core/scope->dir)."
  [scope]
  (when (string? scope)
    (or (let [f (File. ^String scope)]
          (when (and (.isAbsolute f) (.isDirectory f)) (.getAbsolutePath f)))
        (when-let [q (try-resolve 'hive-mcp.project.tree/query-project-by-id)]
          (r/rescue nil
            (when-let [p (:project/path (q scope))]
              (let [f (File. ^String p)]
                (when (.isDirectory f) (.getAbsolutePath f)))))))))

(def default-collectors
  "Live collector leaves. Injectable so tests can stub every I/O boundary."
  {:tag-fn        (fn [params] (cq/carto-search (assoc params :locations? true)))
   :semantic-fn   (fn [params] (sg/semantic-grep params))
   :structural-fn (fn [{:keys [paths pattern]}]
                    (ss/search-files {:paths paths :pattern pattern}))
   :scope->dir-fn #'resolve-scope-dir
   :kg-rank-fn    (fn [params] (cq/batch-call-edges-by-qn params))})

;; =============================================================================
;; Pipeline — mode derivation + per-mode/per-scope collection (isolated)
;; =============================================================================

(defn- blank? [s] (or (nil? s) (and (string? s) (str/blank? s))))

(defn- ->mode-kw [m]
  (when (or (string? m) (keyword? m))
    (case (str/lower-case (name m))
      "tag"        :tag
      "semantic"   :semantic
      "structural" :structural
      nil)))

(defn- identifier-char-shaped?
  "A token carries identifier shape: a separator or suffix that prose words
   never have (`/ ! ? - . _ >`) or a camelCase hump."
  [tok]
  (boolean
   (or (some #(str/includes? tok %) ["/" "!" "?" "-" "." "_" ">"])
       (some (fn [[a b]] (and (Character/isLowerCase (char a))
                              (Character/isUpperCase (char b))))
             (partition 2 1 tok)))))

(defn exact-query-name
  "Pure (CARTO-SEARCH-EXACT): when `query` is ONE identifier-shaped token
   (`scan-files!`, `StructuralOutlineProvider`, `ns.a/derive-x`), the short
   form name the tag leg should match EXACTLY — the part after the last `/`
   for a qualified name. nil for prose, multi-token queries and plain words,
   and for a token ending in `/` (`foo/`, `/re/`): the tag leg would read a
   `/re/` name filter as a regex, not as an exact name."
  [query]
  (when (string? query)
    (let [t (str/trim query)]
      (when (and (not (str/blank? t))
                 (not (str/ends-with? t "/"))
                 (= :bare-symbol (planner/classify-kind t))
                 (identifier-char-shaped? t))
        (let [i (str/last-index-of t "/")
              n (if i (subs t (inc i)) t)]
          (when-not (str/blank? n) n))))))

(defn derive-modes
  "Decide which query models to run. Explicit `:modes` (seq of
   tag/semantic/structural, string or keyword) wins. Otherwise auto-derive
   from the params present:
     non-blank :query                       → :semantic
     present   :pattern                      → :structural
     any of ns/name/form/vis/lang filter     → :tag
     :query that is one identifier-shaped
       token (`exact-query-name`)            → :tag as well, matched by name
   If nothing else is enabled, default to :tag (so a bare scope listing
   still returns something)."
  [{:keys [query pattern ns-pattern name-pattern form-type visibility lang modes]}]
  (if (seq modes)
    (vec (distinct (keep ->mode-kw modes)))
    (let [has-tag?    (some #(not (blank? %))
                            [ns-pattern name-pattern form-type visibility lang])
          has-sem?    (not (blank? query))
          has-struct? (some? pattern)
          exact?      (some? (exact-query-name query))]
      (cond-> []
        has-sem?                                            (conj :semantic)
        has-struct?                                         (conj :structural)
        (or has-tag? exact? (and (not has-sem?) (not has-struct?))) (conj :tag)))))

(defn tag-leg-failure
  "Pure: the reason a tag-leg read cannot be trusted, or nil. A read that ran
   out of budget or whose store did not answer returns NO rows with an err
   Result in its metadata; counting that as an answer reports a cut-short read
   as 'nothing matches'."
  [rows]
  (when-let [res (cerr/result-of rows)]
    (when (cerr/err? res)
      (str "carto-search " (some-> (:error res) name)
           (when-let [b (:budget-ms res)] (str " after " b " ms"))
           (when-let [m (:message res)] (str ": " m))
           "; the zero rows are NOT an answer"))))

(defn- collect-tag
  "Tag mode: ONE multi-scope cq/carto-search call (Qdrant project-id IN).
   Over-fetches 2x the cap to give merge headroom. With no explicit
   :name-pattern, an identifier-shaped :query (`exact-query-name`) becomes the
   exact name filter (CARTO-SEARCH-EXACT). A read that did not complete is
   recorded through `record!` (`tag-leg-failure`), never passed off as zero."
  [collectors {:keys [scopes query ns-pattern name-pattern form-type visibility lang limit]} record!]
  (let [rows ((:tag-fn collectors)
              {:scopes       scopes
               :ns-pattern   ns-pattern
               :name-pattern (if (blank? name-pattern)
                               (exact-query-name query)
                               name-pattern)
               :form-type    form-type
               :visibility   visibility
               :lang         lang
               :limit        (* 2 limit)})]
    (when-let [why (tag-leg-failure rows)]
      (record! :tag (str/join "," scopes) why))
    (mapv (fn [row] (tag-row->hit (:scope row) row)) rows)))

(defn mark-exact-names
  "Pure (CARTO-SEARCH-EXACT): stamp :exact-name? true on every hit whose
   :name equals `exact-name`; hits are returned unchanged when `exact-name`
   is nil."
  [hits exact-name]
  (if (nil? exact-name)
    hits
    (mapv (fn [h] (cond-> h (= exact-name (:name h)) (assoc :exact-name? true)))
          hits)))

(def default-scope-concurrency
  "Scope searches in flight at once when the config cannot be read."
  8)

(def ^:dynamic *scope-concurrency*
  "Scope searches in flight at once for one multi-search call. Each runs on
   a virtual thread (hive-weave bounded-pmap); the bound is what the vector
   store is asked to absorb from one request. nil reads CartoConfig
   :search-scope-concurrency (env CARTO_SEARCH_SCOPE_CONCURRENCY, default 8);
   a test binds a number."
  nil)

(defn scope-concurrency
  "The effective scope fan-out bound: `*scope-concurrency*` when bound, else
   the configured value."
  []
  (or *scope-concurrency*
      (config/pos-int-setting :search-scope-concurrency default-scope-concurrency)))

(m/=> scope-concurrency [:=> [:cat] pos-int?])

(def ^:dynamic *scope-timeout-ms*
  "Longest one scope search may run before the call records it as failed.
   Wider than the store's own search deadline, which normally fires first."
  120000)

(defn shaped-query
  "The text the semantic leg embeds for `query` at `limit`, as
   `sg/plan-params` shapes it. Pure."
  [query limit]
  (:embed-query (sg/plan-params {:query query :limit limit})))

(m/=> shaped-query [:=> [:cat :string int?] [:maybe :string]])

(defn- semantic-one
  "One scope's semantic leg: {:hits [MultiHit] :reason str-or-nil}."
  [collectors {:keys [ns-pattern form-type visibility limit]} vectors [q scope]]
  (let [res (r/rescue ::err
              ((:semantic-fn collectors)
               {:query      q
                :scope      scope
                :ns-pattern ns-pattern
                :form-type  form-type
                :visibility visibility
                :limit      (* 2 limit)
                :vectors    vectors}))]
    (cond
      (= res ::err) {:hits [] :reason "semantic-grep failed"}
      ;; semantic-grep reports a backend contract violation
      ;; (:qdrant/no-embedder, :carto/opaque-backend-rows) as an r/err
      ;; instead of silently answering []. Record it as a per-scope
      ;; failure — never mapv over the error map.
      (r/err? res)  {:hits [] :reason (search-degraded/semantic-reason res)}
      :else         {:hits (mapv (fn [h] (semantic-hit->hit scope h)) res)})))

(defn- collect-semantic
  "Semantic mode over every (query, scope) pair of `qs` x :scopes.

   Each distinct query is embedded ONCE for the whole call
   (`query-embed/vectors` over the shaped texts) and the vector is handed to
   every scope (:vectors), instead of each scope embedding it again. The
   pairs then run concurrently on virtual threads (bounded by
   `*scope-concurrency*`), each with rescue isolation. Failures are recorded
   through `record!` (q mode scope reason) in pair order, so the :errors
   order does not depend on which search finished first. Cosine scores are
   comparable across scopes.

   -> [[q hits] ...] in `qs` order."
  [collectors {:keys [scopes limit] :as p} qs record!]
  (let [vectors (qembed/vectors (map #(shaped-query % (* 2 limit)) qs))
        pairs   (vec (for [q qs scope scopes] [q scope]))
        one     (bound-fn [pair] (semantic-one collectors p vectors pair))
        raw     (wp/bounded-pmap {:concurrency (scope-concurrency)
                                  :timeout-ms  *scope-timeout-ms*
                                  :fallback    ::timeout}
                                 one pairs)
        outs    (mapv (fn [o] (if (= ::timeout o)
                                {:hits [] :reason "semantic-grep timed out"}
                                o))
                      raw)]
    (doseq [[[q scope] {:keys [reason]}] (map vector pairs outs)
            :when reason]
      (record! q :semantic scope reason))
    (let [by-q (reduce (fn [m [[q _] {:keys [hits]}]] (update m q (fnil into []) hits))
                       {} (map vector pairs outs))]
      (mapv (fn [q] [q (get by-q q [])]) qs))))

(defn- collect-structural
  "Structural mode: resolve each scope->dir then run the AST pattern match
   over that dir, with per-scope rescue isolation. Scopes that do not resolve
   to a directory are recorded and skipped."
  [collectors {:keys [scopes pattern]} record!]
  (into []
        (mapcat
         (fn [scope]
           (if-let [dir ((:scope->dir-fn collectors) scope)]
             (let [res (r/rescue ::err
                         ((:structural-fn collectors) {:paths [dir] :pattern pattern}))]
               (if (= res ::err)
                 (do (record! :structural scope "structural-search failed") [])
                 (mapv (fn [h] (structural-hit->hit scope h)) res)))
             (do (record! :structural scope "scope did not resolve to a directory")
                 [])))
         scopes)))

(defn- kg-enrich
  "Opt-in KG relevance: enrich the top-N qn-bearing hits with :caller-count
   via ONE `batch-call-edges-by-qn` per scope (single gate hold per scope),
   isolated. Hits outside the top-N or without a qn are returned unchanged."
  [collectors hits top-n record!]
  (let [targets  (take top-n (filter :qn hits))
        by-scope (group-by :scope targets)
        cnt-map  (reduce
                  (fn [acc [scope shits]]
                    (let [qns (vec (distinct (keep :qn shits)))
                          res (r/rescue ::err
                                ((:kg-rank-fn collectors) {:scope scope :qns qns}))]
                      (if (= res ::err)
                        (do (record! :kg scope "kg rank-enrich failed") acc)
                        (reduce (fn [m qn]
                                  (assoc m [scope qn]
                                         (get-in res [:qn->caller-cnt qn] 0)))
                                acc qns))))
                  {}
                  by-scope)]
    (mapv (fn [h]
            (if-let [c (get cnt-map [(:scope h) (:qn h)])]
              (assoc h :caller-count c)
              h))
          hits)))

(defn- resolve-scope-vec
  "Coerce :scopes (vec) ∪ :scope (single) into a de-duped, blank-stripped
   scope vector. Empty input falls back to the pwd-resolved default scope."
  [scopes scope]
  (let [s (if (sequential? scopes)
            (into [] (comp (filter string?) (map str/trim) (remove str/blank?) (distinct))
                  scopes)
            [])]
    (cond
      (seq s)             s
      (not (blank? scope)) [(str/trim scope)]
      :else               [(config/resolve-scope-or-pwd nil)])))

(defn query-vec
  "The distinct non-blank query strings of a request, `:query` first, then
   `:queries` in order. `:queries` is a seq of strings; non-string and blank
   entries are dropped."
  [{:keys [query queries]}]
  (into [] (comp (filter string?) (map str/trim) (remove str/blank?) (distinct))
        (cons query (when (sequential? queries) queries))))

(defn multi-search
  "Multi-scope, multi-modal carto search. See the namespace docstring.

   Params:
     :scopes     seq of project-ids / abs paths. Falls back to [:scope] then
                 to the pwd-resolved default scope.
     :scope      single scope (convenience; folded into :scopes).
     :query      natural-language string → semantic mode.
     :queries    seq of query strings, each searched by the semantic leg and
                 merged with :query's hits; the other legs run once.
     :pattern    EDN AST pattern (Clojure data) → structural mode.
     :ns-pattern :name-pattern :form-type :visibility :lang → tag-mode filters.
     :modes      explicit mode override (seq of tag/semantic/structural).
     :limit      max ranked results (default 50).
     :weights    score-weight overrides (see `default-weights`).
     :kg-rank?   when true, enrich top hits with KG caller-count centrality.

   When the semantic leg errored and answered nothing, and the tag leg did
   not run, the queries' words are searched by name instead
   (`search-degraded/lexical-pattern`) and the answer carries :fallback.

   Returns:
     {:results   [ranked MultiHit ...]
      :count     N
      :scopes    [resolved scopes]
      :modes-run [:tag :semantic :structural ...]
      :per-mode  {mode pre-merge-hit-count}
      :errors    [{:mode :scope :reason} ...]   ; :query names the failed query
                                                ; when there were several
      :per-query {query semantic-hit-count}     ; only with several queries
      :degraded  {mode :errored|:empty}   ; only when a mode could not contribute
      :fallback  {:mode :lexical :name-pattern str :count n :reason str}}
                                          ; only when the lexical fallback ran"
  ([params] (multi-search params default-collectors))
  ([{:keys [scopes scope limit weights kg-rank?] :or {limit 50} :as params} collectors]
   (let [qs        (query-vec params)
         multi?    (< 1 (count qs))
         params    (assoc params :query (first qs))
         scope-vec (resolve-scope-vec scopes scope)
         modes     (derive-modes params)
         mode-set  (set modes)
         errors    (atom [])
         record!   (fn [mode sc reason] (swap! errors conj {:mode mode :scope sc :reason reason}))
         p         (assoc params :scopes scope-vec :limit limit)
         tag-hits  (when (mode-set :tag)
                     (let [res (r/rescue ::err (collect-tag collectors p record!))]
                       (if (= res ::err)
                         (do (record! :tag (str/join "," scope-vec) "carto-search failed") [])
                         res)))
         sem-runs  (when (mode-set :semantic)
                     (collect-semantic
                      collectors p qs
                      (fn [q mode sc reason]
                        (swap! errors conj (cond-> {:mode mode :scope sc :reason reason}
                                             multi? (assoc :query q))))))
         sem-hits  (vec (mapcat second sem-runs))
         lex-pat   (when (and (mode-set :semantic) (not (mode-set :tag)) (empty? sem-hits)
                              (some #(= :semantic (:mode %)) @errors))
                     (search-degraded/lexical-pattern (str/join " " qs)))
         lex-hits  (when lex-pat
                     (let [res (r/rescue ::err (collect-tag collectors (assoc p :name-pattern lex-pat) record!))]
                       (if (= res ::err)
                         (do (record! :lexical (str/join "," scope-vec) "lexical fallback failed") [])
                         res)))
         str-hits  (when (mode-set :structural) (collect-structural collectors p record!))
         merged    (reduce mark-exact-names
                           (merge-hits (vec (concat tag-hits sem-hits lex-hits str-hits)))
                           (keep exact-query-name qs))
         enriched  (if kg-rank?
                     (kg-enrich collectors merged (min 25 (* 2 limit)) record!)
                     merged)
         ranked    (rank-merged enriched weights limit)
         per-mode  (cond-> {}
                     (mode-set :tag)        (assoc :tag (count tag-hits))
                     (mode-set :semantic)   (assoc :semantic (count sem-hits))
                     (mode-set :structural) (assoc :structural (count str-hits)))
         degraded  (search-degraded/degraded modes per-mode @errors)]
     (cond-> {:results   ranked
              :count     (count ranked)
              :scopes    scope-vec
              :modes-run modes
              :per-mode  per-mode
              :errors    @errors}
       multi?         (assoc :per-query (into {} (map (fn [[q hs]] [q (count hs)])) sem-runs))
       (seq degraded) (assoc :degraded degraded)
       lex-pat        (assoc :fallback {:mode         :lexical
                                        :name-pattern lex-pat
                                        :count        (count lex-hits)
                                        :reason       (str "the semantic leg failed, so these hits "
                                                           "match the query's words by form name "
                                                           "only; they are not ranked by meaning")})
       :always        (merge (search-degraded/vector-skip @errors scope-vec))))))

;; =============================================================================
;; Contracts. Qns pool qualified, bare, blank and slash-ended names, so the
;; :qn / :loc dedupe keys and the ns-of / name-of nil branches are reached;
;; queries pool identifier-shaped tokens, prose and blanks.
;; =============================================================================

(def Qn
  "A hit's qualified name, as the query models report it."
  [:maybe [:string {:gen/elements ["foo.bar/baz" "a.b/scan-files!" "bare" "" "x/"]}]])

(def Scope [:maybe [:string {:gen/elements ["hive-carto" "hive-mcp"]}]])

(def QueryStr
  "A search query: identifier-shaped, prose, blank or slash-ended."
  [:maybe [:string {:gen/elements ["scan-files!" "ns.a/derive-x" "StructuralOutlineProvider"
                                   "retry backoff" "word" "" "foo/" "/re/"]}]])

(def Sources [:set [:enum :tag :embedding :structural]])

(def MultiHit
  "The unified hit every query model projects into."
  [:map
   [:sources Sources]
   [:qn {:optional true} Qn]
   [:scope {:optional true} Scope]
   [:ns {:optional true} [:maybe :string]]
   [:name {:optional true} [:maybe :string]]
   [:file {:optional true} [:maybe [:string {:gen/elements ["src/a.clj" "src/b.clj"]}]]]
   [:line {:optional true} [:maybe [:int {:min 0 :gen/min 1 :gen/max 50}]]]
   [:embedding-score {:optional true} [:maybe [:schema {:gen/schema [:double {:min -1.0 :max 1.0}]} number?]]]
   [:caller-count {:optional true} [:maybe [:int {:min 0 :gen/max 40}]]]
   [:exact-name? {:optional true} :boolean]])

(def ScorableHit
  "What `score-hit` reads: every key optional."
  [:map
   [:sources {:optional true} [:maybe Sources]]
   [:embedding-score {:optional true} [:maybe [:schema {:gen/schema [:double {:min -1.0 :max 1.0}]} number?]]]
   [:caller-count {:optional true} [:maybe [:int {:min 0 :gen/max 40}]]]
   [:exact-name? {:optional true} [:maybe :boolean]]])

(def Weights
  "Score-weight overrides (see `default-weights`)."
  [:maybe [:map-of [:enum :embedding :tag :structural :kg :multi-source :exact-name]
           [:schema {:gen/schema [:double {:min 0.0 :max 1.0}]} number?]]])

(def Limit [:maybe [:int {:min 0 :gen/max 60}]])

(def RankedHit [:and MultiHit [:map [:score number?]]])

(def Mode [:enum :tag :semantic :structural])

(def SearchParams
  "The params `derive-modes` / `query-vec` / `multi-search` read."
  [:map
   [:query {:optional true} QueryStr]
   [:queries {:optional true} [:maybe [:sequential QueryStr]]]
   [:pattern {:optional true} :any]
   [:ns-pattern {:optional true} [:maybe :string]]
   [:name-pattern {:optional true} [:maybe :string]]
   [:form-type {:optional true} :any]
   [:visibility {:optional true} :any]
   [:lang {:optional true} :any]
   [:modes {:optional true} [:maybe [:sequential [:or :string :keyword]]]]])

(def SearchAnswer
  "`multi-search` answer."
  [:map
   [:results [:vector [:map [:score number?] [:sources Sources]]]]
   [:count [:int {:min 0}]]
   [:scopes [:vector :string]]
   [:modes-run [:vector Mode]]
   [:per-mode [:map-of Mode [:int {:min 0}]]]
   [:errors [:vector [:map [:mode :keyword] [:reason :string]]]]])

(m/=> ns-of [:=> [:cat Qn] [:maybe :string]])
(m/=> name-of [:=> [:cat Qn] [:maybe :string]])
(m/=> tag-row->hit [:=> [:cat Scope [:map [:qn {:optional true} Qn] [:scope {:optional true} Scope]]] MultiHit])
(m/=> semantic-hit->hit [:=> [:cat Scope [:map [:qn {:optional true} Qn] [:score {:optional true} [:maybe number?]]]] MultiHit])
(m/=> structural-hit->hit [:=> [:cat Scope [:map [:file {:optional true} [:maybe :string]]]] MultiHit])
(m/=> hit-key [:=> [:cat [:map [:qn {:optional true} Qn] [:scope {:optional true} Scope]]]
               [:or [:tuple [:= :qn] Scope :string] [:tuple [:= :loc] Scope :any :any]]])
(m/=> merge-two [:=> [:cat MultiHit MultiHit] MultiHit])
(m/=> merge-hits [:=> [:cat [:sequential MultiHit]] [:vector MultiHit]])
(m/=> score-hit [:function [:=> [:cat ScorableHit] number?] [:=> [:cat ScorableHit Weights] number?]])
(m/=> rank-merged [:=> [:cat [:sequential MultiHit] Weights Limit] [:vector RankedHit]])
(m/=> merge-and-rank [:=> [:cat [:map [:hits {:optional true} [:maybe [:sequential MultiHit]]]
                                  [:weights {:optional true} Weights]
                                  [:limit {:optional true} Limit]]]
                      [:vector RankedHit]])
(m/=> resolve-scope-dir [:=> [:cat :any] [:maybe :string]])
(m/=> exact-query-name [:=> [:cat QueryStr] [:maybe :string]])
(m/=> derive-modes [:=> [:cat SearchParams] [:vector Mode]])
(m/=> tag-leg-failure [:=> [:cat :any] [:maybe :string]])
(m/=> mark-exact-names [:=> [:cat [:sequential MultiHit] [:maybe :string]] [:sequential MultiHit]])
(m/=> query-vec [:=> [:cat SearchParams] [:vector :string]])
(m/=> multi-search [:function [:=> [:cat SearchParams] SearchAnswer]
                    [:=> [:cat SearchParams [:map-of :keyword ifn?]] SearchAnswer]])
