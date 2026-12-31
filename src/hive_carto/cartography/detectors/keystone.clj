;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.keystone
  "Keystone detector — top-K load-bearing fns by centrality.

   Algorithm
   ---------
   1. Enumerate every def in `:scope` via `cq/carto-search`.
   2. Build the undirected call graph by sweeping `cq/carto-callees`
      across the qn universe — one query per qn, results merged into a
      `[caller callee]` edge vec.
   3. Score every node with the M1.4 centrality scorers
      (`pagerank-scores`, `betweenness-scores`) over the same edge set.
   4. Per node: reverse-impact-size = `(count (carto-callers qn))`
      (direct only — transitive closure is left to the caller via
      `carto_impact`).
   5. Composite score = 0.6·pr-norm + 0.4·bt-norm where each component
      is min-max normalized over the present node set. Composite is also
      the row :confidence.
   6. Output rows sorted by composite DESC; the dispatcher applies
      `:limit` / `:min-confidence` post-hoc.

   M2.4 of the carto graph-native power-up (EPIC 20260430013944-45c4acca).
   Depends on M1.4 centrality scorers.

   Output shape (per `core/register!` contract)
     {:qn :file :line :reason :confidence
      :centrality-pagerank :centrality-betweenness
      :reverse-impact-size}

   Use case: pre-refactor warning. Pairs with M3.6 carto-vcs-refactor
   preview — \"you're about to touch a keystone, review reverse-impact
   closure first\".

   The detector tolerates missing carto-store data: an empty scope
   yields `[]` rather than throwing. Exceptions inside per-node
   queries collapse to empty edge sets — never propagated."
  (:require [hive-carto.carto-editing.queries :as cq]
            [hive-carto.artisan.carto.suggest.scorers.centrality :as cent]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]
            [clojure.string]))

;; =============================================================================
;; Pure helpers
;; =============================================================================

(defn- safe-callees
  "Return `[caller callee]` edge tuples for `qn` in `scope`. Empty seq on
   any failure — keystone scoring must not propagate query errors."
  [qn scope]
  (rescue []
    (->> (cq/carto-callees {:qn qn :scope scope})
             (keep :qn)
             (map (fn [callee] [qn callee])))))

(defn build-call-edges
  "Build `[caller callee]` edge vec from a sequence of carto-search rows.
   Stable order: edges are ordered by row enumeration. Tolerates per-row
   query failures (collapse to empty edges for that row).

   Pure-ish: side-effect surface lives in `safe-callees`."
  [rows scope]
  (into []
        (mapcat (fn [{:keys [qn]}]
                  (safe-callees qn scope)))
        rows))

(defn min-max-normalize
  "Min-max normalize a {node → score} map into [0.0, 1.0].
   Constant-score input collapses to 0.0 for every node (no signal)."
  [scores]
  (if (empty? scores)
    {}
    (let [vs    (vals scores)
          lo    (double (apply min vs))
          hi    (double (apply max vs))
          span  (- hi lo)]
      (if (zero? span)
        (zipmap (keys scores) (repeat 0.0))
        (into {}
              (map (fn [[k v]]
                     [k (/ (- (double v) lo) span)]))
              scores)))))

(def ^:private pagerank-weight
  "Composite score weight for normalized PageRank."
  0.6)

(def ^:private betweenness-weight
  "Composite score weight for normalized betweenness centrality."
  0.4)

(defn composite-score
  "Weighted sum of normalized centrality scores. Both inputs in [0,1]."
  [pr-norm bt-norm]
  (+ (* pagerank-weight (or pr-norm 0.0))
     (* betweenness-weight (or bt-norm 0.0))))

(defn- format-reason
  [pr bt impact]
  (str "Keystone — PageRank " (format "%.4f" (double pr))
       ", betweenness " (format "%.2f" (double bt))
       ", " impact " direct callers"))

(defn rows->candidates
  "Pure scoring kernel. Given carto-search rows + edge vec + caller-count
   lookup, return canonical detector rows sorted by :confidence DESC.

   Rows whose composite score is 0.0 (no inbound or outbound edges in the
   scope) are dropped — they cannot be keystones by definition."
  [rows edges qn->caller-count]
  (let [pr-raw (cent/pagerank-scores edges)
        bt-raw (cent/betweenness-scores edges)
        pr-n   (min-max-normalize pr-raw)
        bt-n   (min-max-normalize bt-raw)]
    (->> rows
         (keep
          (fn [{:keys [qn file line]}]
            (let [pr   (get pr-raw qn 0.0)
                  bt   (get bt-raw qn 0.0)
                  prn' (get pr-n qn 0.0)
                  btn' (get bt-n qn 0.0)
                  comp (composite-score prn' btn')
                  imp  (get qn->caller-count qn 0)]
              (when (pos? comp)
                {:qn                     qn
                 :file                   file
                 :line                   line
                 :reason                 (format-reason pr bt imp)
                 :confidence             (double comp)
                 :centrality-pagerank    (double pr)
                 :centrality-betweenness (double bt)
                 :reverse-impact-size    imp}))))
         (sort-by :confidence >)
         vec)))

;; =============================================================================
;; Carto adapter
;; =============================================================================

(defn- enumerate-rows
  "Enumerate every def in `scope`. Empty vec on failure.

   Passes `:locations? false` — keystone scoring only needs `:qn`. Skipping
   the per-row `snippet->location` file IO drops a 50s+ hot path off the
   carto-search budget at 5000-row enumerations."
  [scope]
  (rescue []
    (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000 :locations? false})))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn in-scope-rows
  "Keep only the rows that name a form with a source file: the forms the
   scope itself defines. A row whose :file is nil is a var the index knows
   of but the scope does not own (e.g. `clojure.core/let`). Its centrality is
   real and it is useless to a caller asking which of THEIR forms is
   load-bearing, and it outranks the real hub (measured on acme-smells:
   `clojure.core/let` ranked #1 with confidence 1.0, file nil).

   The rows still feed the call-edge graph through `run-fn`, so centrality is
   computed over the whole graph; this only decides which nodes are REPORTED."
  [rows]
  (filterv (fn [{:keys [file]}]
             (and (string? file) (not (clojure.string/blank? file))))
           rows))

(defn reportable
  "Keep the candidates a caller can act on as keystones: forms with at least
   one direct caller, outside test sources unless `include-tests?`."
  [candidates include-tests?]
  (filterv (fn [{:keys [file reverse-impact-size]}]
             (and (pos? (or reverse-impact-size 0))
                  (or include-tests? (not (core/test-source? file)))))
           candidates))

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored:
     :scope (str, required) — project-id like \"hive-knowledge\"

   :limit / :min-confidence are applied post-hoc by the dispatcher.

   Uses `cq/batch-call-edges-by-qn` for O(1)-gate-trip enumeration
   (the legacy per-row `safe-callees`/`safe-caller-count` path remained
   defined for tests + small-N use, but cannot scale past ~50 rows under
   the qn-query-gate).

   Only `in-scope-rows` are scored and reported; the edge graph is still
   built from every enumerated row."
  [{:keys [scope include-tests]}]
  (let [scope' (when (string? scope) (not-empty (clojure.string/trim scope)))]
    (if-not scope'
      []
      (let [rows        (enumerate-rows scope')
            qns         (mapv :qn rows)
            batched     (cq/batch-call-edges-by-qn {:qns qns :scope scope'})
            qn->callees (:qn->callees batched)
            ccnt        (:qn->caller-cnt batched)
            edges       (vec
                         (mapcat (fn [{:keys [qn]}]
                                   (map (fn [c] [qn c]) (get qn->callees qn [])))
                                 rows))]
        (reportable (rows->candidates (in-scope-rows rows) edges ccnt)
                    (true? include-tests))))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :keystone
 {:name        "keystone"
  :description (str "Top-K load-bearing fns by centrality "
                    "(PageRank + betweenness). Surfaces fns whose "
                    "removal/refactor has highest blast radius. "
                    "Confidence = composite normalized centrality. "
                    "Pairs with carto-vcs-refactor preview.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "def" "defmulti" "defprotocol"}
                :relations           #{:depends-on}
                :params-keys         #{:scope :include-tests}}})
