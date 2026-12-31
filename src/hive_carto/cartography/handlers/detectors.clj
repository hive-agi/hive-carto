;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.detectors
  "MCP handlers for the carto detector dispatcher.

   Two thin facades over `hive-carto.cartography.detectors.core`:
     - handle-carto-detect-list : enumerate registered detectors
     - handle-carto-detect      : run one detector, filter, cap, sort

   Per-detector logic lives in sibling namespaces under
   `hive-carto.cartography.detectors.*` and registers itself via
   `core/register!` at namespace load time."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.cache :as detect-cache]
            [hive-carto.cartography.handlers.answer-rows :as answer-rows]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int]]
            [hive-carto.cartography.handlers.multi-search :as multi-search]
            [hive-carto.cartography.handlers.overlay-rows :as overlay]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.scope-path :as scope-path]
            [hive-carto.cartography.detectors.all]
            [hive-dsl.result :refer [guard]]
            [hive-carto.cartography.detectors.verify-rung :as verify-rung]
            [hive-carto.cartography.detectors.coverage :as detect-coverage]))

;; =============================================================================
;; Coercion helpers
;; =============================================================================

(def ^:private default-limit 50)

(def metric-keys
  "Row :metrics a caller may rank by (complexity rows carry them)."
  #{:cyclomatic :nesting-depth :arity :body-loc :rebinding})

(def ^:private rank-values
  "Accepted rank_by spellings; nil means the detector's default."
  (into #{nil "confidence" "score"} (map name) metric-keys))

(defn- coerce-min-confidence
  "Coerce :min-confidence param to a double. Strings are parsed.
   Out-of-range numbers are clamped to [0.0, 1.0]. nil → 0.0."
  [v]
  (let [n (cond
            (nil? v)     0.0
            (number? v)  (double v)
            (string? v)  (guard NumberFormatException 0.0
                           (Double/parseDouble v))
            :else        0.0)]
    (cond
      (< n 0.0) 0.0
      (> n 1.0) 1.0
      :else     n)))

;; =============================================================================
;; Handlers
;; =============================================================================

(defn handle-carto-detect-list
  "List registered detectors. Returns text-result with shape:
     {:command \"carto_detect_list\"
      :count   N
      :detectors [{:key :name :description} ...]}"
  [_params]
  (let [entries (detectors/list-detectors)]
    (text-result
     {:command   "carto_detect_list"
      :count     (count entries)
      :detectors entries})))

(defn rank-rows
  "Pure: filter `rows` to :confidence >= `min-conf`, rank, and cap at `lim`.
   Returns {:total <count after filter> :rows <capped vector>}.

   The default is :confidence descending then :score descending; :score
   reverses their priority. A `metric-keys` rank (e.g. :cyclomatic) orders by
   that entry of the row's :metrics descending, then :score; a row with no
   such metric counts as zero. Missing scores count as zero. :qn ascending
   breaks remaining ties."
  ([rows min-conf lim]
   (rank-rows rows min-conf lim :confidence))
  ([rows min-conf lim rank-by]
   (let [filtered (filterv #(>= (:confidence % 0.0) min-conf) rows)
         rank-key (fn [r]
                    (let [confidence (- (double (:confidence r 0.0)))
                          score      (- (double (or (:score r) 0)))
                          qn         (str (:qn r))]
                      (cond
                        (= :score rank-by)         [score confidence qn]
                        (metric-keys rank-by)      [(- (double (or (get-in r [:metrics rank-by]) 0)))
                                                    score qn]
                        :else                      [confidence score qn])))]
     {:total (count filtered)
      :rows  (into [] (take lim) (sort-by rank-key filtered))})))

(defn scope-root
  "The root directory `scope` resolves to on this host, as carto search
   resolves it (an absolute-path scope is its own root), or nil."
  [scope]
  (anchor/-root (multi-search/scope-root-anchor anchor/*anchor*) scope))

(defn rows-in-scope
  "Hold detector `rows` to the root of `scope`, using carto search's root
   resolution and row predicate. `:root-fn` and `:rebase` are injectable for
   tests; production uses the host anchor and the worktree overlay.

   Returns {:rows kept :dropped {:outside-scope-roots n}}. A scope with no
   root keeps every row, since no row can then be proven foreign."
  ([scope rows]
   (rows-in-scope scope rows {:root-fn scope-root
                              :rebase overlay/rebase-into-worktree}))
  ([scope rows {:keys [root-fn rebase] :or {rebase (fn [rows _] rows)}}]
   (if-let [root (root-fn scope)]
     (let [{kept :rows dropped :dropped}
           (answer-rows/rows-under-scope-roots (constantly root)
                                               (rebase rows scope))
           n (get dropped :out-of-scope 0)]
       {:rows kept :dropped (cond-> {} (pos? n) (assoc :outside-scope-roots n))})
     {:rows (vec rows) :dropped {}})))

(defn- checkout-warning [rows returned dropped]
  (let [issues (cond-> []
                 (some #(= :unresolved (:kind %)) rows) (conj "some routes could not be resolved")
                 (< (count returned) (count rows)) (conj "some findings were omitted by result limits")
                 (seq dropped) (conj "some findings were outside the checkout"))]
    (when (seq issues)
      (str "PARTIAL: " (str/join "; " issues) "."))))

(defn handle-carto-detect
  "Run a registered detector and return ranked candidates.

   Params: :detector (required), :scope (defaults to the current scope),
   :limit (default 50), :min-confidence (default 0.0), and :rank-by (wire
   alias :rank_by). A \"confidence\" or \"score\" override takes precedence
   over the detector's default; a metric name (`metric-keys`, e.g.
   \"cyclomatic\") ranks by that entry of each row's :metrics. Other params
   (:paths among them) are passed to the detector. Worktree copies below the
   scope root are dropped (:include-worktrees keeps them), and test code too
   with :exclude-tests; both counts land in :dropped.
   Every detector's rows are bounded to the scope root before ranking;
   :dropped {:outside-scope-roots n} reports rows belonging to another
   checkout. Reports :coverage {:indexed n :expected m :ratio r} when
   measured, and :partial with a warning when coverage is low or unavailable
   or the detector was budget-truncated."
  [{:keys [detector scope limit min-confidence rank-by rank_by paths qn] :as raw-params}]
  (cond
    (or (nil? detector)
        (and (string? detector) (str/blank? detector)))
    (error-result
     (str "Provide 'detector' — one of: "
          (str/join ", " (map :key (detectors/list-detectors)))))

    (nil? (detectors/get-detector detector))
    (error-result
     (str "Unknown detector: " detector
          ". Available: "
          (str/join ", " (map :key (detectors/list-detectors)))))

    (not (contains? rank-values (some-> (if (some? rank_by) rank_by rank-by) name)))
    (error-result (str "Invalid rank_by: expected one of "
                       (str/join ", " (sort (map pr-str (remove nil? rank-values)))) "."))

    :else
    (let [scope'   (config/resolve-scope-or-pwd
                    (when (string? scope) (not-empty (str/trim scope))))
          lim      (or (coerce-int limit) default-limit)
          min-conf (coerce-min-confidence min-confidence)
          entry    (detectors/get-detector detector)
          checkout? (= :checkout (:input-source entry))
          rank     (or (keyword (or rank_by rank-by)) (:rank-by entry) :confidence)
          ;; A cross-scope detector asked for several scopes answers rows from
          ;; each of them: no single root can admit those, so none is applied.
          multi?   (and (get-in entry [:footprint :cross-scope?])
                        (seq (common/coerce-string-vec (:scopes raw-params))))
          root     (when-not multi?
                     (cond-> (scope-root scope') checkout? scope-path/canonical-scope))
          params   (-> raw-params
                       (dissoc :rank-by :rank_by)
                       (assoc :scope          scope'
                              :limit          lim
                              :min-confidence min-conf)
                       (cond-> checkout? (assoc :checkout-root root :paths paths :qn qn)))
          envelope (try
                     (detect-cache/run-detector-cached detector params)
                     (catch Exception e
                       (let [d (ex-data e)]
                         (if (= ::detectors/run-fn-failed (:type d))
                           {::error (or (:cause d) (ex-message e))}
                           (throw e)))))]
      (if (and (map? envelope) (contains? envelope ::error))
        (error-result (str "Detector '" (:name entry) "' failed: " (::error envelope)))
        (let [{coverage-error :error :as measurement}
              (when-not checkout? (detect-coverage/scope-coverage scope'))
              coverage             (when-not coverage-error measurement)
              truncated?           (:partial envelope)
              coverage-warning     (when-not checkout?
                                     (cond
                                       coverage-error
                                       (str "PARTIAL: index coverage measurement failed: " coverage-error)

                                       (nil? coverage)
                                       (str "PARTIAL: index coverage could not be verified; retry the detector "
                                            "or run `carto auto scope=" scope' "`.")

                                       (:partial? coverage)
                                       (str "PARTIAL: index covers " (:ratio coverage)
                                            " of the scope's source files; run `carto auto scope=" scope' "`.")))
              index-warning        (if coverage-warning
                                     (str coverage-warning
                                          (when truncated?
                                            " A carto query was also budget-truncated during this run."))
                                     (when truncated?
                                       (str "PARTIAL: a carto query was budget-truncated during this "
                                            "run (scope likely too large / scan incomplete). Results are "
                                            "NOT authoritative — re-scan to completion or narrow the scope.")))
              {admitted :rows dropped :dropped} (rows-in-scope scope' (:ok envelope [])
                                                                (cond-> {:root-fn (constantly root)}
                                                                  (not checkout?) (assoc :rebase overlay/rebase-into-worktree)))
              {in-scope :rows copies :dropped} (scope-path/exclude-copies
                                                (constantly root) admitted (answer-rows/copy-filter raw-params))
              {filtered-count :total
               capped         :rows} (rank-rows in-scope min-conf lim rank)
              warning (or (when checkout? (checkout-warning in-scope capped dropped)) index-warning)
              dropped (merge dropped copies)]
          (text-result
           (cond-> {:command        "carto_detect"
                    :detector       (:name entry)
                    :scope          scope'
                    :limit          lim
                    :min-confidence min-conf
                    :total          filtered-count
                    :count          (count capped)
                    :partial        (some? warning)
                    :cache          {:source  (:source envelope)
                                     :elapsed (:elapsed envelope)
                                     :ttl-ms  (:ttl-ms envelope)}
                    :dropped        dropped
                    :results        capped}
             coverage (assoc :coverage (dissoc coverage :partial?))
             warning  (assoc :warning warning))))))))

(defn coverage-response
  "Pure core of `carto_coverage`: run COVERAGE-FN (scope -> coverage map, the
   shape of `verify-rung/coverage-datalog`) for SCOPE and shape the answer.
   Returns {:ok envelope} or {:error message}; a throwing coverage-fn is an
   error, never an empty gradient."
  [scope coverage-fn]
  (try
    (let [{:keys [total by-rung pct query ladder]} (coverage-fn scope)]
      {:ok {:command "carto_coverage"
            :scope   scope
            :total   (or total 0)
            :by-rung by-rung
            :pct     pct
            :ladder  ladder
            :query   query}})
    (catch Exception e
      {:error (str "carto_coverage failed for scope " (pr-str scope) ": " (ex-message e))})))

(defn handle-carto-coverage
  "Verify-ladder coverage gradient for a scope: share of public defns per
   rung (1 structural, 2 malli, 3 typed, 5 proof), plus the datalog query that
   states the aggregation. Read-only.

   Params:
     :scope (str) - project-id or abs path (default: carto config / pwd)

   Result envelope:
     {:command \"carto_coverage\" :scope :total :by-rung :pct :ladder :query}"
  [{:keys [scope]}]
  (let [scope' (config/resolve-scope-or-pwd
                (when (string? scope) (not-empty (str/trim scope))))
        {:keys [ok error]} (coverage-response scope' verify-rung/coverage-datalog)]
    (if error
      (error-result error)
      (text-result ok))))
