;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.purity-taint
  "Purity-taint detector — effect-set tagging via BFS from impure roots.

   Algorithm
   ---------
   1. Enumerate every def in `:scope` via `cq/carto-search`.
   2. Build the call graph from TWO edge sources, merged into one
      `[caller callee]` vec:
        a. `build-call-edges` - KG `:depends-on`, project-internal only.
        b. `source-effect-edges` - clj-kondo var-usages, which is the ONLY
           source of edges to `clojure.core/*` and `java.*`. The KG holds
           edges solely between INDEXED forms, so without (b) no impure root
           is reachable and every scope scores 100% pure.
   3. For each defn, compute :effect-set ⊆ (effect-tags), the tag set of
      the effect vocabulary (built-ins :clock :state :io :network
      :concurrency :dynamic, plus any registered tag), via forward BFS through callees: `effect-of-callee` tags a callee qn;
      transitive callees contribute via deeper BFS hops.
   `source-effect-edges` throws rather than returning no edges, because an
   empty result is indistinguishable from a scope with no effects.

   The vocabulary is owned by `hive-shape.rewrite.effect-vocab` and is OPEN:
   a consumer registers roots through its `register!` seam. Everything this
   namespace re-exports therefore resolves at CALL time — see `effective-roots`
   for why a value re-export could not."
  (:require [clojure.string :as str]
            [hive-spi.log.ports :as log]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.scan.kondo-data :as kd]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.rewrite.effect-vocab :as vocab]))

;; =============================================================================
;; Impure root vocabulary
;; =============================================================================

(defn effective-roots
  "Impure-root vocabulary as it stands RIGHT NOW: the built-in baseline plus
   whatever a consumer has registered through
   `hive-shape.rewrite.effect-vocab/register!`.

   A function, not a def. The value re-export this replaced captured the
   baseline map at namespace load, so nothing registered after that load was
   ever visible to the detector, however correct the registration."
  ([] (vocab/effective-roots))
  ([scope] (vocab/effective-roots scope)))

(defn effect-tags
  "The set of effect tags an :effect-set can contain RIGHT NOW: every tag of
   `effective-roots`. The vocabulary's own definition, read at call time, so
   this namespace never carries a second, hand-written copy that goes stale
   when the vocabulary gains a tier."
  ([] (into (sorted-set) (vals (effective-roots))))
  ([scope] (into (sorted-set) (vals (effective-roots scope)))))

(def ^:private bfs-budget
  "Hard cap on nodes visited per per-defn forward BFS to keep run-fn bounded
   on dense graphs."
  2000)

;; =============================================================================
;; Pure helpers (testable without carto-store)
;; =============================================================================

(def effect-of-callee
  "Pure lookup: effect-keyword for an impure-root `qn`, else nil. Re-exported
   from `hive-shape.rewrite.effect-vocab/effect-of-callee`.

   A FUNCTION re-export, so it resolves the registry at call time and a
   consumer's `register!` reaches it with no reload. That is the difference
   between this var and the value re-export that used to sit above it."
  vocab/effect-of-callee)

(defn build-callee-index
  "Build {caller-qn → #{callee-qn}} from edge vec [[caller callee] ...]."
  [edges]
  (reduce (fn [idx [a b]]
            (update idx a (fnil conj #{}) b))
          {}
          edges))

(defn direct-effects
  "Map {qn → #{effect-tags}} for DIRECT hits only — for each qn, the
   tags of its direct callees that match `impure-roots`. Used both as
   a building block for `compute-effect-sets` and as a standalone
   summary for tests/REPL."
  [callee-idx]
  (into {}
        (keep (fn [[caller callees]]
                (let [tags (into #{} (keep effect-of-callee) callees)]
                  (when (seq tags)
                    [caller tags]))))
        callee-idx))

(defn call-graph->effect-edges
  "Promote: clj-kondo `:call-graph` rows -> `[caller-qn impure-root-qn]` edges.

   Keeps only rows whose callee is an impure root; rows missing a caller or
   callee coordinate are dropped. Pure."
  [call-graph]
  (into []
        (keep (fn [{:keys [caller-ns caller-fn callee-ns callee-fn]}]
                (when (and caller-ns caller-fn callee-ns callee-fn)
                  (let [callee (str callee-ns "/" callee-fn)]
                    (when (effect-of-callee callee)
                      [(str caller-ns "/" caller-fn) callee])))))
        call-graph))

(defn compute-effect-sets
  "Forward BFS per qn through `callee-idx`, collecting all impure-root
   tags reached.

   Returns {qn → {:effects #{...} :direct? bool}} for tainted qns only.
   Pure qns are omitted from the result map.

   :direct? is true when at least one tag came from a callee one hop
   away from `qn`; false when ALL tags arrived via transitive callees.

   `qns` is the seq of defns to score (i.e. carto-search row qns)."
  [qns callee-idx]
  (letfn [(walk [start]
            (let [direct-callees (get callee-idx start #{})
                  direct-tags    (into #{} (keep effect-of-callee) direct-callees)]
              (loop [frontier  (->> direct-callees (remove #(contains? direct-tags %)) set)
                     visited   (conj direct-callees start)
                     effects   direct-tags
                     budget    bfs-budget]
                (cond
                  (or (zero? budget) (empty? frontier))
                  {:effects effects
                   :direct? (boolean (seq direct-tags))}

                  :else
                  (let [hop-tags  (into #{} (keep effect-of-callee) frontier)
                        next-front (->> frontier
                                        (mapcat #(get callee-idx % #{}))
                                        (remove visited)
                                        (into #{}))]
                    (recur next-front
                           (into visited frontier)
                           (into effects hop-tags)
                           (max 0 (- budget (count next-front)))))))))]
    (into {}
          (keep (fn [qn]
                  (let [r (walk qn)]
                    (when (seq (:effects r))
                      [qn r]))))
          qns)))

(defn format-reason
  "Render :reason text for a tagged defn. Effect tags rendered alphabetical
   for stable diffing across runs."
  [{:keys [effects direct?]}]
  (let [tags (->> effects (map name) sort (str/join ","))]
    (str "Effect-tainted: " tags
         (if direct? " (direct call)" " (transitive)"))))

(defn rows->candidates
  "Pure scoring kernel. Given carto-search rows + effect-map (output of
   `compute-effect-sets`), return canonical detector rows sorted by
   :confidence DESC then :qn ASC for stability.

   Rows whose qn has no entry in effect-map (i.e. pure) are dropped —
   the detector surfaces taint, not cleanliness."
  [rows effect-map]
  (->> rows
       (keep (fn [{:keys [qn file line]}]
               (when-let [{:keys [effects direct?]} (get effect-map qn)]
                 {:qn         qn
                  :file       file
                  :line       line
                  :reason     (format-reason {:effects effects :direct? direct?})
                  :confidence (if direct? 1.0 0.95)
                  :effect-set effects
                  :direct?    (boolean direct?)})))
       (sort-by (juxt (comp - :confidence) :qn))
       vec))

(defn row->smell
  "Project a detector row to the `:purity-taint` :hive.formula/smell the
   rule-chain consumes. nil when the row carries no effects — an untainted
   defn is not a boundary candidate — or when it lacks a qn/file coordinate.

   The row is coordinate-only: `:source`/`:args` are acquired later by
   `formulas.hydrate`."
  [{:keys [qn file line effect-set direct?]}]
  (when (and (string? qn) (string? file) (seq effect-set))
    (cond-> {:kind       :purity-taint
             :qn         qn
             :file       file
             :effect-set (set effect-set)
             :direct?    (boolean direct?)}
      line (assoc :line line))))

;; =============================================================================
;; Carto adapter
;; =============================================================================

(defn build-call-edges
  "Build [caller callee] edge vec from a sequence of carto-search rows.

   Uses `cq/batch-call-edges-by-qn` for O(1) gate-trips (was 5000 per-row
   `safe-callees` calls — same fault class keystone hit). Stable order:
   edges are ordered by row enumeration."
  [rows scope]
  (let [qns      (mapv :qn rows)
        batched  (cq/batch-call-edges-by-qn {:qns qns :scope scope})
        qn->cs   (:qn->callees batched)]
    (into []
          (mapcat (fn [{:keys [qn]}]
                    (map (fn [callee] [qn callee]) (get qn->cs qn []))))
          rows)))

(def source-file-budget
  "Hard cap on files handed to clj-kondo in one detector run."
  4000)

(defn source-effect-edges
  "Collect: `[caller-qn impure-root-qn]` edges read from clj-kondo var-usages
   over the files backing `rows`.

   The KG `:depends-on` graph holds edges only BETWEEN INDEXED FORMS, and
   `clojure.core/*` / `java.*` are never indexed, so no impure root is ever
   reachable through it. These edges supply the taint sources the BFS needs.

   Throws `:purity-taint/source-analysis-unavailable` when clj-kondo cannot
   answer: a detector that cannot SEE effects must not report their absence."
  [rows]
  (let [files  (into [] (comp (keep :file) (distinct)) rows)
        capped (into [] (take source-file-budget) files)]
    (when (> (count files) source-file-budget)
      (log/warn "purity-taint: analyzing" source-file-budget "of" (count files)
                "files - taint from the remainder is INVISIBLE this run"))
    (let [data (kd/resolve-for-files {:files capped})]
      (when-let [err (:error data)]
        (throw (ex-info "purity-taint: clj-kondo source analysis unavailable"
                        {:error :purity-taint/source-analysis-unavailable
                         :cause err
                         :message (:message data)
                         :files (count capped)})))
      (call-graph->effect-edges (:call-graph data)))))

(defn- enumerate-rows
  "Enumerate every def in `scope`. Empty vec on failure."
  [scope]
  (rescue []
    (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000})))

;; =============================================================================
;; run-fn
;; =============================================================================

(defn run-fn
  "Detector entry-point. See ns docstring for algorithm + scoring.

   `params` keys honored:
     :scope (str, required) — project-id like \"hive-knowledge\"

   :limit / :min-confidence are applied post-hoc by the dispatcher."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [rows  (enumerate-rows scope')
            edges (into (build-call-edges rows scope')
                        (source-effect-edges rows))
            idx   (build-callee-index edges)
            qns   (mapv :qn rows)
            emap  (compute-effect-sets qns idx)]
        (rows->candidates rows emap)))))

;; =============================================================================
;; Registration (top-level side effect, per detector contract)
;; =============================================================================

(core/register!
 :purity-taint
 {:name        "purity-taint"
  :description (str "Effect-set tagging via BFS from impure roots "
                    "(atom/swap!/IO/clock/network/future/resolve). Each "
                    "defn gets an :effect-set drawn from the effect "
                    "vocabulary (see effect-tags); pure "
                    "defns omitted. Closes the ttrack DIP rule and feeds "
                    "M4.1 auto-suite (which property laws are safe).")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn" "defn-"}
                :relations           #{:depends-on}
                :params-keys         #{:scope}}})
