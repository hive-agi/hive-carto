;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cycle-detect
  "Cycle detection at the namespace level.

   Algorithm
   ---------
   1. Enumerate every def in `:scope` via `cq/carto-search`.
   2. Build NS-LEVEL adjacency `from-ns -> {to-ns -> weight}` where each
      def -> callee edge maps to `(ns-of def) -> (ns-of callee)` and the
      weight is the count of underlying def-level edges. Self-loops (def
      calls another def in the same ns) are dropped.
   3. Run Tarjan's strongly-connected-components over the unweighted
      projection.
   4. For each SCC of size >= 2:
        - Compute the set of intra-SCC edges (both endpoints in the SCC).
        - Pick the lowest-weight edge as the suggested min-cut hint.
        - Emit one canonical result row referencing the alphabetically
          first ns in the SCC, with `:cycle` and `:suggested-cut`
          attached as detector-specific extras.

   Form-level cycle detection is intentionally skipped — local recursion
   and sibling-call patterns produce too much noise to be actionable.

   Confidence scoring
   ------------------
     0.95 — 2-node cycle (mutual recursion at ns level — sharp signal)
     0.7  — 3 to 5 nodes (still tractable to break manually)
     0.5  — >= 6 nodes (large tangle — needs human review)

   Output shape (per `core/register!` contract)
     {:qn :file :line :reason :confidence :cycle :suggested-cut}

   The detector tolerates missing carto-store data: an empty scope
   yields `[]` rather than throwing."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.structural.graph :as graph]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- ns-of
  "Return the namespace portion of a qualified name `ns/name`, or nil
   when the qn is malformed / unqualified."
  [qn]
  (when (and qn (string? qn))
    (when-let [i (str/last-index-of qn "/")]
      (subs qn 0 i))))

;; =============================================================================
;; Tarjan's strongly-connected-components (pure, testable)
;; =============================================================================

(defn find-sccs
  "Tarjan's SCC algorithm — delegates to `structural.graph/find-sccs`.

   `adj` is a map `{node -> coll-of-nodes}`. Returns a vector of SCC
   vectors (each inner vec is one SCC, including singletons). Order
   within an SCC is reverse-DFS-finish order; ordering across SCCs is
   reverse topological.

   Recursion depth is bounded by the longest acyclic path in `adj`;
   safe for ns-count graphs (hundreds of nodes max)."
  [adj]
  (graph/find-sccs adj))

;; =============================================================================
;; Min-cut suggestion + scoring (pure)
;; =============================================================================

(defn- weighted-edges
  "Flatten weighted adjacency `{from {to weight}}` into a seq of
   `[from to weight]` triples."
  [w-adj]
  (for [[from tos] w-adj
        [to w]     tos]
    [from to w]))

(defn min-cut-edge
  "Given an SCC node-set and weighted ns-adjacency, return the
   lowest-weight intra-SCC edge as `{:from :to :weight}`, or nil when
   the SCC contains no internal edges (degenerate)."
  [scc-set w-adj]
  (let [internal (->> (weighted-edges w-adj)
                      (filter (fn [[from to _]]
                                (and (scc-set from) (scc-set to)))))]
    (when (seq internal)
      (let [[f t w] (first (sort-by #(nth % 2) internal))]
        {:from f :to t :weight w}))))

(defn- score-cycle
  "Confidence band for a cycle of `n` namespaces."
  [n]
  (cond
    (= n 2)   0.95
    (<= n 5)  0.7
    :else     0.5))

(defn scc-candidates
  "Pure helper: given a weighted ns-adjacency `{from {to weight}}`,
   return a vector of candidate maps for every SCC of size >= 2.

   Each candidate map shape:
     {:cycle         [ns-name ...]    ;; alphabetically sorted
      :size          int
      :suggested-cut {:from :to :weight}
      :confidence    float}

   Coupling-free: callers can drive this from real carto data or from
   synthetic adjacency in tests."
  [w-adj]
  (let [unweighted (into {} (map (fn [[k v]] [k (vec (keys v))])) w-adj)
        sccs       (find-sccs unweighted)]
    (->> sccs
         (filter (fn [scc] (>= (count scc) 2)))
         (mapv (fn [scc]
                 (let [scc-set      (set scc)
                       sorted-cycle (vec (sort scc))
                       cut          (min-cut-edge scc-set w-adj)
                       size         (count scc)]
                   {:cycle         sorted-cycle
                    :size          size
                    :suggested-cut cut
                    :confidence    (score-cycle size)}))))))

;; =============================================================================
;; Carto adapter — turns enumerated rows + callee walks into ns adjacency
;; =============================================================================

(defn- enumerate-rows
  "Enumerate every def in `scope`. Empty vec on failure."
  [scope]
  (rescue []
    (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000})))

(defn build-ns-adjacency
  "Aggregate def-level edges into ns-level weighted adjacency.

   `rows` is a seq of carto-search hits `{:qn ...}`. Uses
   `cq/batch-call-edges-by-qn` to fetch every row's outgoing edges in
   ONE gated batch (replaces the legacy O(N) per-row `callees-of` calls
   that took ~5000 gate-trips and 30+ min on hive-knowledge-scale scopes).

   Self-loops (callee in same ns) are dropped.

   Returns `{from-ns {to-ns weight}}`."
  [rows scope]
  (let [qns      (mapv :qn rows)
        batched  (cq/batch-call-edges-by-qn {:qns qns :scope scope})
        qn->cs   (:qn->callees batched)]
    (reduce
     (fn [acc {:keys [qn]}]
       (let [from-ns (ns-of qn)]
         (if-not from-ns
           acc
           (reduce
            (fn [acc2 callee]
              (let [to-ns (ns-of callee)]
                (if (or (nil? to-ns) (= from-ns to-ns))
                  acc2
                  (update-in acc2 [from-ns to-ns] (fnil inc 0)))))
            acc
            (get qn->cs qn [])))))
     {}
     rows)))

(defn- ns->row
  "Pick a representative carto row for `ns-name` to drive :file/:line on
   the candidate. Returns nil when nothing in `rows` lives under that ns."
  [ns-name rows]
  (some (fn [r] (when (= (ns-of (:qn r)) ns-name) r)) rows))

(defn- candidate->result
  "Convert an `scc-candidates` entry to the canonical detector row.
   `:cycle-size` carries the count the confidence band was picked from."
  [{:keys [cycle size suggested-cut confidence]} rows]
  (let [head   (first cycle)
        rep    (ns->row head rows)
        cut-s  (when suggested-cut
                 (str ". Suggested cut: "
                      (:from suggested-cut)
                      " -> "
                      (:to suggested-cut)
                      " (weight "
                      (:weight suggested-cut)
                      ")"))
        reason (str "Namespace cycle (" size " ns): "
                    (str/join " -> " cycle)
                    cut-s)]
    {:qn            head
     :file          (:file rep)
     :line          (:line rep)
     :reason        reason
     :confidence    confidence
     :cycle         cycle
     :cycle-size    size
     :suggested-cut suggested-cut}))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored: :scope (str, required). :limit/:min-confidence
   are applied post-hoc by the dispatcher."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [rows  (enumerate-rows scope')
            w-adj (build-ns-adjacency rows scope')
            cands (scc-candidates w-adj)]
        (mapv #(candidate->result % rows) cands)))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :cycle-detect
 {:name        "cycle-detect"
  :description (str "Walk :depends-on edges at the namespace level, find "
                    "strongly-connected components of size >= 2 via "
                    "Tarjan, and propose a minimum-weight edge as the "
                    "suggested cut. Form-level cycles are intentionally "
                    "skipped — too noisy to be actionable.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "def"}
                :relations           #{:depends-on}
                :params-keys         #{:scope}}})
