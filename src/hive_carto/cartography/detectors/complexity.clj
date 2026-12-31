;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.complexity
  "Structural-complexity detector — cyclomatic branch density, control-flow
   nesting depth, arglist width, body length and let-rebinding runs.

   Four dimensions, each measured from the verbatim `defn` source over a
   rewrite-clj zipper. A row carries every metric and names the dimensions
   that crossed threshold under `:dimensions`; `:worst` is the single
   dimension furthest past its limit, which is what a remediation picks on.

   ## Metric contract

   `:cyclomatic`  1 + Σ decision-points, where a decision point is one of
                  if / if-not / if-let / if-some / when / when-not /
                  when-let / when-some / when-first / doseq / for / loop /
                  while (1 each), a `cond` test/expr pair other than :else,
                  a `case` or `condp` branch other than the trailing
                  default, a `catch` clause, and (count args)-1 for `and`
                  and `or`.

   `:nesting-depth` max nesting of control-flow and BINDING forms in the
                  body. `and`/`or`/`->`/`->>`/`do` and collection literals
                  do not nest; `let`/`loop`/`try`/`fn` and `#()` do.

   `:arity`       widest fixed arglist; a `&` rest param counts as one, and
                  a destructuring form counts as one.

   `:rebinding`   longest run of one symbol re-bound inside a single
                  `let`/`loop` binding vector — the `split-rebound-symbol`
                  precondition.

   Cyclomatic and nesting-depth are deliberately separate: a `cond` ladder
   is branchy and flat, a validator pyramid is both. Collapsing them into
   one score hides which remediation applies.

   ## Thresholds

   Defaults are percentiles of the measured hive-carto distribution, not
   folklore — see `default-thresholds`. Every one is overridable per call.

   Reads source verbatim via `cq/carto-source`, never the index snippet:
   a form long enough to be complex is long enough to be elided
   (`:elided-content-read`), so an index-backed read could not fire."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.scope-path :as scope-path]
            [hive-carto.cartography.detectors.core :as core]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-carto.artisan.action-algebra.zip :refer [children head-sym parse safe-sexpr]]
            [hive-carto.cartography.detectors.zip-forms :refer [arglist-locs nests?]]
            [hive-carto.artisan.action-algebra.defn-form :as defn-form]
            [hive-carto.cartography.admission :as admission]))

(def ^:private search-limit 5000)

;; =============================================================================
;; Value objects
;; =============================================================================

(def Metrics
  "Structural metrics for one top-level form."
  [:map {:closed true}
   [:cyclomatic pos-int?]
   [:nesting-depth nat-int?]
   [:arity nat-int?]
   [:body-loc pos-int?]
   [:rebinding nat-int?]])

(def default-thresholds
  "Dimension limits. A form is flagged on a dimension when its metric is
   STRICTLY greater than the limit.

   Calibrated, not chosen: measured over hive-carto, n=3825 defns in 442
   files, 2026-08-27. :cyclomatic, :nesting-depth and :body-loc sit at p95;
   :arity sits between p95 (3) and p99 (5); :rebinding sits at 0 because
   rebinding is rare rather than merely uncommon — only 31 of 3825 forms
   (0.8%) rebind a symbol at all, so any rebinding is signal."
  {:cyclomatic    9
   :nesting-depth 6
   :arity         4
   :body-loc      48
   :rebinding     0})

(def ^:private dimension-order
  "Ranking order when several dimensions trip at once — the one whose
   remediation is most mechanical comes first."
  [:nesting-depth :cyclomatic :rebinding :arity :body-loc])

(def ComplexitySmell
  "Closed complexity smell keyed by the flagged dimension."
  (let [dimension (into [:enum] dimension-order)]
    [:map {:closed true}
     [:kind dimension]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:metrics Metrics]
     [:dimensions [:vector dimension]]]))

;; =============================================================================
;; Promote — cyclomatic (pure)
;; =============================================================================

(def ^:private unit-branch-heads
  '#{if if-not if-let if-some
     when when-not when-let when-some when-first
     doseq for loop while catch})

(defn- cond-points
  "Test/expr pairs in a `cond`, excluding the `:else` pair."
  [loc]
  (->> (rest (children loc))
       (partition 2)
       (remove #(= :else (safe-sexpr (first %))))
       count))

(defn- clause-points
  "Branches in a `case`/`condp` form, excluding a trailing default.
   `drop-n` skips the head plus the dispatch operands."
  [loc drop-n]
  (quot (count (drop drop-n (children loc))) 2))

(defn- decision-points
  "Decision points contributed by `loc` itself — not its subtree."
  [loc]
  (let [h (head-sym loc)]
    (cond
      (nil? h)                        0
      (contains? unit-branch-heads h) 1
      (= 'cond h)                     (cond-points loc)
      (= 'case h)                     (clause-points loc 2)
      (= 'condp h)                    (clause-points loc 3)
      (or (= 'and h) (= 'or h))       (max 0 (- (count (children loc)) 2))
      :else                           0)))

(defn- cyclomatic*
  "1 + Σ decision-points over the whole subtree rooted at `loc`."
  [loc]
  (inc (reduce + 0 (map #(+ (decision-points %)
                            (dec (cyclomatic* %)))
                        (children loc)))))

;; =============================================================================
;; Promote — nesting depth (pure)
;; =============================================================================

(defn- max-depth*
  "Deepest nesting of counted forms in the subtree rooted at `loc`, given
   that `loc` sits at depth `d`."
  [loc d]
  (let [d' (if (nests? loc) (inc d) d)]
    (reduce max d' (map #(max-depth* % d') (children loc)))))

;; =============================================================================
;; Promote — arity + rebinding (pure)
;; =============================================================================

(defn- param-count
  "Parameters in an arglist vector loc. `&` is not a parameter; the rest
   symbol after it is. A destructuring form counts as one parameter."
  [vec-loc]
  (->> (children vec-loc)
       (map safe-sexpr)
       (remove #(= '& %))
       count))

(defn- widest-arity [defn-loc]
  (reduce max 0 (map param-count (arglist-locs defn-loc))))

(defn- binding-run
  "How many times a symbol is RE-bound in a `let`/`loop` binding vector,
   maximised over the symbols bound there. A vector that binds every name
   once yields 0 — the count is of rebindings, not of bindings."
  [loc]
  (if-let [bv (first (filter #(= :vector (z/tag %)) (children loc)))]
    (->> (children bv)
         (partition 2)
         (map (comp safe-sexpr first))
         (filter symbol?)
         frequencies
         vals
         (reduce max 0)
         dec
         (max 0))
    0))

(defn- max-rebinding*
  [loc]
  (let [here (if (contains? '#{let loop} (head-sym loc)) (binding-run loc) 0)]
    (reduce max here (map max-rebinding* (children loc)))))

;; =============================================================================
;; Promote — the metric map (pure)
;; =============================================================================

(defn metrics-of
  "Pure: Result of the Metrics of a `defn` source string. Error
   `:source/unreadable` when the source will not parse."
  [source]
  (r/let-ok [root (parse source)]
    (r/ok {:cyclomatic    (cyclomatic* root)
           :nesting-depth (max-depth* root 0)
           :arity         (widest-arity root)
           :body-loc      (count (str/split-lines source))
           :rebinding     (max-rebinding* root)})))

;; =============================================================================
;; Promote — dimensions + row (pure)
;; =============================================================================

(defn over-thresholds
  "Pure: dimensions of `metrics` strictly over `thresholds`, ordered by
   remediation mechanicality. [] when the form is within every limit."
  [metrics thresholds]
  (into []
        (filter (fn [dim]
                  (when-let [limit (get thresholds dim)]
                    (> (get metrics dim 0) limit))))
        dimension-order))

(defn- severity
  "Worst overshoot ratio across `dims`, as a multiple of the limit."
  [metrics thresholds dims]
  (reduce max 1.0
          (map (fn [dim]
                 (/ (double (get metrics dim 0))
                    (double (max 1 (get thresholds dim 1)))))
               dims)))

(defn- confidence
  "0.55 at the threshold, saturating at 0.95 by 3x over. The metric is a
   fact; the confidence expresses how likely the form is worth splitting."
  [ratio]
  (min 0.95 (+ 0.55 (* 0.2 (max 0.0 (- ratio 1.0))))))

(defn- reason [qn metrics dims]
  (format "defn '%s' is over the complexity budget on %s (cyclomatic %d, nesting-depth %d, arity %d, body-loc %d, rebinding %d)."
          qn
          (str/join ", " (map name dims))
          (:cyclomatic metrics) (:nesting-depth metrics)
          (:arity metrics) (:body-loc metrics) (:rebinding metrics)))

(defn- round-half-up
  "Nearest long to a finite non-negative double, halves rounding up. Agrees with the platform round on that domain."
  [x]
  {:pre [(not (neg? x))]}
  (let [f (long x)]
    (if (>= (- x f) 0.5) (inc f) f)))

(defn row->smell
  "Project a detector row to ComplexitySmell, with :kind set to :worst.
   Return nil if :worst is not a known complexity dimension."
  [{:keys [worst line] :as row}]
  (when (some #{worst} dimension-order)
    (cond-> (assoc (select-keys row [:qn :file :metrics :dimensions]) :kind worst)
      (some? line) (assoc :line line))))

(defn formula-proposal
  "Return a formula preview proposal for a nesting-depth, rebinding or body-loc
   row, else nil: {:formula-smell :command}, the smell carrying the row's
   coordinates and metrics only."
  [{:keys [worst] :as row}]
  (when (#{:nesting-depth :rebinding :body-loc} worst)
    (let [smell (dissoc (row->smell row) :line)]
      {:formula-smell smell :command (str "carto formula smell=" (pr-str smell))})))

(defn source->row
  "Return the detector row for a `defn`, or nil if within budget or unparseable.
   For nesting-depth, rebinding and body-loc, include a formula preview
   proposal."
  [{:keys [qn file line source thresholds]}]
  (let [thresholds (merge default-thresholds thresholds)
        metrics (:ok (metrics-of source))]
    (when-let [dims (and metrics (not-empty (over-thresholds metrics thresholds)))]
      (let [ratio (severity metrics thresholds dims)
            row {:qn qn :file file :line line
                 :reason (reason qn metrics dims)
                 :confidence (confidence ratio)
                 :metrics metrics :thresholds thresholds
                 :dimensions dims :worst (first dims)
                 :overshoot (round-half-up (* 100.0 ratio)) :score ratio}]
        (if-let [proposal (formula-proposal row)]
          (assoc row :proposal proposal)
          row)))))

;; =============================================================================
;; Collect — carto bridges (guard missing data)
;; =============================================================================

(defn- search-form-type
  "Indexed rows of `form-type` in `scope`. A search that fills `search-limit`
   was cut short, so it is recorded as budget-exhausted: the detector cache
   then answers :partial instead of passing a truncated list off as whole."
  [form-type scope]
  (let [rows (rescue []
               (cq/carto-search {:form-type form-type :scope scope :limit search-limit}))]
    (when (>= (count rows) search-limit)
      (cerr/record-result! ::search
                           {:error   :carto/budget-exhausted
                            :message (str "complexity: the " form-type " search of " scope
                                          " reached its " search-limit "-row cap; narrow with paths")}))
    rows))

(defn abs-paths
  "`paths` (a string or strings) as absolute directories or files: a relative
   path is read against `root`, an absolute one kept; blanks dropped, and a
   relative path with no `root` dropped. Pure."
  [root paths]
  (let [root' (when (and (string? root) (str/starts-with? root "/"))
                (str/replace root #"/+$" ""))]
    (into []
          (comp (filter string?) (map str/trim) (remove str/blank?)
                (keep #(cond (str/starts-with? % "/") (str/replace % #"/+$" "")
                             root'                   (str root' "/" (str/replace % #"^\./|/+$" ""))))
                (distinct))
          (if (string? paths) [paths] paths))))

(defn- definition-content
  "Verbatim source of `qn`. Not the index snippet — see ns docstring."
  [qn scope]
  (rescue nil
    (cq/carto-source {:qn qn :scope scope})))

(defn forms-by-name
  "Pure: a file's whole source string -> {fn-name-string -> [verbatim-source ...]}
   for every top-level `defn`/`defn-` form.

   The source of each form is read the SAME way as the per-qn path and the
   calibration ground truth: `z/string` of the top-level loc, which is the
   exact span `carto-source` returns via `structural/extract-form`. So the
   metrics computed from a form found here are byte-identical to the metrics
   the old one-`carto-source`-per-form loop produced.

   A name defined by more than one form in the file maps to a vector of length
   > 1; the caller treats that as ambiguous and resolves it through the
   single-qn fallback rather than guessing which form the qn meant. Returns nil
   when the source will not parse."
  [file-source]
  (rescue nil
    (loop [loc (z/of-string file-source)
           acc {}]
      (if (or (nil? loc) (z/end? loc))
        acc
        (let [nm   (when (defn-form/defn-loc? loc)
                     (some-> loc z/down z/right safe-sexpr))
              acc' (if (symbol? nm)
                     (update acc (name nm) (fnil conj []) (z/string loc))
                     acc)]
          (recur (z/right loc) acc'))))))

(defn file-defns
  "Pure: a file's whole source -> `[{:qn :line :source} ...]` for every
   top-level `defn`/`defn-`, the qn built from the file's `ns` form. Read the
   same way as `forms-by-name`, so the metrics match the index-backed path.
   [] when the source will not parse or declares no namespace."
  [file-source]
  (or (rescue nil
        (loop [loc (z/of-string file-source {:track-position? true})
               ns-name nil
               acc []]
          (if (or (nil? loc) (z/end? loc))
            (if ns-name acc [])
            (let [h    (head-sym loc)
                  nm   (when (defn-form/defn-loc? loc)
                         (some-> loc z/down z/right safe-sexpr))
                  ns'  (or ns-name (when (= 'ns h) (some-> loc z/down z/right safe-sexpr str)))
                  acc' (if (and ns' (symbol? nm))
                         (conj acc {:qn (str ns' "/" (name nm))
                                    :line (first (z/position loc))
                                    :source (z/string loc)})
                         acc)]
              (recur (z/right loc) ns' acc')))))
      []))

(def ^:private source-exts #{".clj" ".cljc" ".cljs"})

(defn- source-files
  "Clojure source files at or under the absolute `paths`, worktree copies below
   `root` left out. Filesystem read."
  [root paths]
  (->> paths
       (mapcat #(file-seq (java.io.File. ^String %)))
       (filter #(.isFile ^java.io.File %))
       (map #(.getPath ^java.io.File %))
       (filter (fn [p] (some #(str/ends-with? p %) source-exts)))
       (remove #(scope-path/worktree-copy? root %))
       distinct
       sort))

(defn- file-forms
  "Read `file` off disk ONCE and index its top-level defn/defn- sources by
   name. nil when the file is absent, unreadable, or will not parse — the
   caller then falls back to the per-qn read for that form."
  [file]
  (some-> (rescue nil (slurp file)) forms-by-name))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- ->limit
  "Coerce a threshold override to a long. MCP delivers numeric params as
   STRINGS, and an uncoerced one reaches the `>` comparison as a String and
   throws ClassCastException at detector runtime rather than at the boundary.
   nil and unparseable values fall through to the default."
  [v]
  (cond
    (number? v) (long v)
    (string? v) (parse-long (str/trim v))
    :else       nil))

(defn- scope-root
  "Absolute directory `scope` names: an absolute-path scope is its own root,
   else the project directory carto resolves it to; nil when unresolved."
  [scope]
  (if (str/starts-with? scope "/")
    (str/replace scope #"/+$" "")
    (rescue nil (some-> (config/scope->project-dir scope) str))))

(defn- rows-under-paths
  "Rows over threshold for every defn in the source files under `abs`, read
   straight off disk: one parse per file, no index search, so the answer is
   whole for the slice however large the repository. Filesystem read."
  [root abs thresholds]
  (into []
        (comp (mapcat (fn [file]
                        (admission/check-cancelled!)
                        (map #(assoc % :file file)
                             (some-> (rescue nil (slurp file)) file-defns))))
              (keep (fn [{:keys [qn file line source]}]
                      (source->row {:qn qn :file file :line line :source source
                                    :thresholds thresholds}))))
        (source-files root abs)))

(defn- run-thresholds
  "Threshold overrides of a run: the numeric (or numeric-string) raw limits
   keyed by dimension, as {dimension limit}; unparseable and absent ones are
   left to the defaults."
  [raw-limits]
  (into {}
        (keep (fn [[k v]] (when-let [n (->limit v)] [k n])))
        raw-limits))

(defn- indexed-row
  "The detector row of one index search `row` of `file`, or nil. `by-name` is
   the file's defn sources by name."
  [{:keys [scope thresholds]} by-name file {:keys [qn line]}]
  (let [nm      (some-> qn (str/split #"/") peek)
        sources (get by-name nm)
        source  (if (= 1 (count sources))
                  (first sources)
                  ;; nil/unreadable/unparseable file, or a name
                  ;; shared by 0 or >1 forms — the per-qn read
                  ;; owns this case (the one definition of
                  ;; "source of a qn").
                  (definition-content qn scope))]
    (when source
      (source->row {:qn qn :file file :line line :source source
                    :thresholds thresholds}))))

(defn- rows-from-index
  "Rows over threshold for every indexed defn of `scope`.
   Collect by FILE, not by form: the search rows already carry :file and
   :line, so grouping needs no extra query. Each file is read once and its
   defn sources indexed by name, instead of one `carto-source` round-trip
   per form (O(files) disk reads, not O(forms) store round-trips)."
  [scope thresholds]
  (->> (concat (search-form-type "defn" scope)
               (search-form-type "defn-" scope))
       (group-by :file)
       (mapcat
        (fn [[file rows]]
          (admission/check-cancelled!)
          (let [by-name (when (not-empty (str file)) (file-forms file))]
            (keep #(indexed-row {:scope scope :thresholds thresholds} by-name file %)
                  rows))))))

(defn run-fn
  "Measure defn/defn- forms in :scope and return the rows over threshold,
   ranked by confidence. Overrides: :max-cyclomatic, :max-nesting,
   :max-arity, :max-body-loc, :max-rebinding (numbers or numeric strings).

   :paths (directories or files, absolute or relative to the scope root)
   narrows the run to the source under them, read from disk, so a slice of a
   300k-line repository answers whole and fast. Without :paths every indexed
   defn of the scope is measured; when the index search fills its row cap the
   run is recorded budget-exhausted and the answer says partial."
  [{:keys [scope paths max-cyclomatic max-nesting max-arity max-body-loc
           max-rebinding]}]
  (let [scope'     (when (string? scope) (not-empty (str/trim scope)))
        thresholds (run-thresholds {:cyclomatic    max-cyclomatic
                                    :nesting-depth max-nesting
                                    :arity         max-arity
                                    :body-loc      max-body-loc
                                    :rebinding     max-rebinding})
        root       (when scope' (scope-root scope'))
        abs        (abs-paths root paths)]
    (cond
      (not scope')
      []

      (seq abs)
      (->> (rows-under-paths root abs thresholds)
           (sort-by :confidence >)
           vec)

      :else
      (->> (rows-from-index scope' thresholds)
           (sort-by :confidence >)
           vec))))

;; =============================================================================
;; Registration
;; =============================================================================

(core/register!
 :complexity
 {:name        "complexity"
  :description (str "Flag `defn` forms over a structural-complexity budget on "
                    "any of four independent dimensions: cyclomatic branch "
                    "density, control-flow nesting depth, arglist width, body "
                    "length, and longest let-rebinding run. Each row carries "
                    "every metric plus :dimensions / :worst, so a remediation "
                    "can select on the dimension rather than on one blended "
                    "score. Thresholds are percentiles of the measured "
                    "hive-carto distribution and are overridable per call.")
  :run-fn      #'run-fn
  :rank-by     :score
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "defn-"}
                :relations           #{}
                :params-keys         #{:scope :paths :max-cyclomatic :max-nesting
                                       :max-arity :max-body-loc :max-rebinding}}})
