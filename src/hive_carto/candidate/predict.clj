;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.predict
  "Predictors: a move's objective delta, estimated without touching the
   territory.

   A predictor reads the Carto index and the Action Algebra planner and nothing
   else. Every objective it cannot derive from the plan alone is named in
   `:delta/unpredicted` and emitted as an abstention, never as a number.

   A relocation additionally scores itself by its Kernighan-Lin /
   Fiduccia-Mattheyses GAIN over the moved form's own neighbourhood, through
   the very `solver` folds `objective/evaluate` measures with, so the
   incremental number and a from-scratch recount agree by construction."
  (:require [clojure.string :as str]
            [hive-carto.artisan.action-algebra.core :as aa]
            [hive-carto.artisan.action-algebra.resolve-ctx :as resolve-ctx]
            [hive-carto.artisan.action-algebra.tier :as tier]
            [hive-carto.artisan.carto.read :as cq]
            [hive-carto.artisan.carto.suggest.solver :as solver]
            [hive-carto.candidate.action-source :as action-source]
            [hive-carto.candidate.move :as move]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-dsl.result :as r]))

;;; ---------------------------------------------------------------------------
;;; L0 — pure estimation
;;; ---------------------------------------------------------------------------

(defn plan-estimates
  "Objective components a plan verdict already states for itself."
  [verdict]
  (let [consequence (:consequence verdict)
        impact (get-in verdict [:conformal-delta :impact])]
    (cond-> {}
      (nat-int? (:op-count consequence))
      (assoc :migration-cost
             (move/estimated (:op-count consequence) :static-plan))

      (coll? (:files-touched consequence))
      (assoc :touched-files
             (move/estimated (count (:files-touched consequence)) :static-plan))

      (coll? impact)
      (assoc :blast-radius
             (move/estimated (count impact) :static-plan)))))

(defmulti move-effect
  "Extra predicted objective components for one action variant, given its plan
   verdict. Returns a map of metric -> PredictedMetric, or nil for none.

   The verdict handed to a method additionally carries `::scope`, the project
   scope the calling predictor was built with. A method that needs the Carto
   index reads the scope from there and REFUSES when it is absent — it never
   falls back to a default project."
  (fn [action _verdict] (:adt/variant action)))

(defmethod move-effect :default [_action _verdict] nil)

(defn- complete-delta
  "Fill every named objective the estimates do not ESTIMATE with an explicit
   abstention, and name every one of them in `:delta/unpredicted`.

   A component a predictor already supplied as an abstention keeps its own
   reason — a refusal that says why is more informative than the generic one —
   and is still counted as unpredicted, because it carries no number."
  [predictor objective-keys estimates]
  (let [estimated? (fn [k]
                     (= :estimated (:predicted/status (get estimates k))))
        silent (into (sorted-set) (remove estimated?) objective-keys)]
    (move/predicted-delta
     predictor
     (into estimates
           (comp (remove #(contains? estimates %))
                 (map (fn [k] [k (move/abstain :requires-observation)])))
           silent)
     silent)))

;;; ---------------------------------------------------------------------------
;;; L0 — the local (Fiduccia-Mattheyses) gain of one relocation
;;; ---------------------------------------------------------------------------

(def locally-updatable-objectives
  "Objective components one relocation updates from its own neighbourhood.

   `:coupling` is deliberately NOT one of them. `objective/evaluate` measures
   it through `solver/count-coupling-violations`, whose per-cluster
   `max(0, out-edges - :max-coupling)` clamp needs each affected cluster's
   ABSOLUTE out-edge total and the evaluating caller's `:max-coupling` knob. A
   move's neighbourhood carries neither, so a relocation abstains on
   `:coupling` instead of shipping the cut-edge number under its name."
  [:cut-edge-count :api-surface])

(defn- label
  "Partition label of `qn` under the partition a `:action/move-form` rewrites:
   its owning namespace. nil when the qn is unqualified."
  [qn]
  (tier/ns-of qn))

(defn- cross-edge-count
  "`:cut-edge-count` restricted to `edges` — `solver/cross-edges`, the fold
   `objective/raw-vector` counts that metric with."
  [edges assignment]
  (count (solver/cross-edges edges assignment)))

(defn- surface-count
  "`:api-surface` restricted to `edges` — `solver/cluster-public-surface`,
   summed exactly as `objective/raw-vector` sums it."
  [edges assignment]
  (transduce (map (comp count val))
             +
             0
             (solver/cluster-public-surface edges assignment)))

(defn move-form-gain
  "Kernighan-Lin / Fiduccia-Mattheyses gain of relocating one form. PURE.

   `adjacency`:
     {:qn         the relocated qn
      :from-ns    its namespace now
      :to-ns      its namespace after the move
      :callers    #{u}      every u carrying an edge u -> qn
      :callees    #{w}      every w carrying an edge qn -> w
      :callers-of {w #{u}}  the COMPLETE caller set of every callee w whose own
                            namespace is `from-ns` or `to-ns` — no other node's
                            api-surface membership can flip, and for a callee
                            outside both namespaces the lone edge qn -> w
                            already yields its exact (zero) contribution}

   Returns `{:cut-edge-count d :api-surface d}` — candidate MINUS baseline, the
   sign convention of `objective/evaluate`'s `:objective/delta`. Every edge the
   move cannot change contributes identically on both sides and cancels, so
   folding the evaluator's own solver functions over the changed edges alone
   yields the whole-graph delta.

   nil when any participating qn carries no namespace: an unlabelled neighbour
   is an unknown, and an unknown gets no number here."
  [{:keys [qn from-ns to-ns callers callees callers-of]}]
  (let [neighbours (into #{}
                         (comp cat (remove #(= qn %)))
                         [callers callees
                          (keys callers-of) (mapcat val callers-of)])
        labels (into {} (map (juxt identity label)) neighbours)]
    (when (and (string? qn) (string? from-ns) (string? to-ns)
               (every? some? (vals labels)))
      (let [incident (into #{}
                           cat
                           [(map (fn [u] [u qn]) (remove #(= qn %) callers))
                            (map (fn [w] [qn w]) (remove #(= qn %) callees))])
            surface (into incident
                          (mapcat (fn [[w us]]
                                    (map (fn [u] [u w]) (remove #(= w %) us))))
                          callers-of)
            before (assoc labels qn from-ns)
            after (assoc labels qn to-ns)]
        {:cut-edge-count (- (cross-edge-count incident after)
                            (cross-edge-count incident before))
         :api-surface (- (surface-count surface after)
                         (surface-count surface before))}))))

;;; ---------------------------------------------------------------------------
;;; L1 — the relocation predictor's one territory read
;;; ---------------------------------------------------------------------------

(defn- authoritative-neighbours
  "Caller (`:in`) or callee (`:out`) qns of `qn` from the Carto index.

   nil unless Carto answered with a complete row set. A qn absent from the
   index, an exhausted query budget and a truncated projection all read as
   nil, NEVER as the empty set: an empty neighbourhood would score every
   relocation as a zero-gain no-op."
  [dir qn scope]
  (let [rows (r/rescue nil
               (case dir
                 :in (cq/carto-callers {:qn qn :scope scope})
                 :out (cq/carto-callees {:qn qn :scope scope})))
        answer (cerr/result-of rows)]
    (when (and (some? rows)
               (r/ok? answer)
               (not (:truncated (:ok answer))))
      (into #{} (keep :qn) rows))))

(defn- move-form-adjacency
  "Carto adjacency for one relocation, or `{:refusal reason}`.

   `verdict` must carry `::scope` — the scope the predictor was built with —
   and the planner's resolved destination namespace under
   `[:move :target :ns]`. Every fact this cannot resolve is a named refusal, so
   an unresolved move is never confused with a move that changes nothing."
  [action verdict]
  (let [qn (:qn action)
        scope (::scope verdict)
        from-ns (label qn)
        to-ns (get-in verdict [:move :target :ns])]
    (cond
      (not (and (string? scope) (seq scope)))
      {:refusal :unresolved-scope}

      (nil? from-ns)
      {:refusal :unqualified-source-qn}

      (not (and (string? to-ns) (seq to-ns)))
      {:refusal :unresolved-target-ns}

      :else
      (let [callers (authoritative-neighbours :in qn scope)
            callees (authoritative-neighbours :out qn scope)
            boundary (when callees
                       (into #{} (filter #(#{from-ns to-ns} (label %))) callees))
            callers-of (when boundary
                         (reduce (fn [acc w]
                                   (if-let [us (authoritative-neighbours
                                                :in w scope)]
                                     (assoc acc w us)
                                     (reduced nil)))
                                 {}
                                 boundary))]
        (if (and callers callees callers-of)
          {:qn qn
           :from-ns from-ns
           :to-ns to-ns
           :callers callers
           :callees callees
           :callers-of callers-of}
          {:refusal :carto-did-not-answer})))))

(defmethod move-effect :action/move-form
  [action verdict]
  (let [adjacency (move-form-adjacency action verdict)
        gain (when-not (:refusal adjacency) (move-form-gain adjacency))
        reason (or (:refusal adjacency) :unlabelled-neighbour)]
    (into {:coupling (move/abstain :requires-cluster-totals)}
          (map (fn [k]
                 [k (if-some [d (get gain k)]
                      (move/estimated d :incremental)
                      (move/abstain reason))]))
          locally-updatable-objectives)))

;;; ---------------------------------------------------------------------------
;;; L1 — predictors
;;; ---------------------------------------------------------------------------

(defrecord AbstainingPredictor [id objective-keys]
  action-source/IMovePredictor
  (predictor-id [_] id)
  (predict-delta [_ _action]
    (move/abstaining-delta id objective-keys)))

(defn abstaining-predictor
  "The honest zero: every objective explicitly unpredicted."
  ([] (abstaining-predictor "abstaining" []))
  ([id objective-keys] (->AbstainingPredictor id (vec objective-keys))))

(defrecord StaticPlanPredictor [id scope objective-keys]
  action-source/IMovePredictor
  (predictor-id [_] id)
  (predict-delta [_ action]
    (let [ctx (resolve-ctx/resolve-ctx (move/context-request action scope))
          plan (r/rescue (r/err :enumeration/plan-threw {:action action})
                         (aa/plan action ctx))]
      (cond
        (r/err? plan)
        (r/err :enumeration/unplannable-action {:action action :cause plan})

        (nil? (:patch (:ok plan)))
        (r/err :enumeration/plan-without-patch {:action action})

        :else
        (let [verdict (:ok plan)]
          (complete-delta
           id objective-keys
           (merge (plan-estimates verdict)
                  (r/rescue nil
                    (move-effect action (assoc verdict ::scope scope))))))))))

(defn static-plan-predictor
  "Predict from the Carto index and the AA planner alone.

   Refuses with the same three keywords, at the same three conditions, as the
   deleted observing target-world closure, so an unplannable action is still
   filtered before the budget."
  ([scope] (static-plan-predictor "static-plan" scope []))
  ([id scope objective-keys]
   (->StaticPlanPredictor id scope (vec objective-keys))))

;;; ---------------------------------------------------------------------------
;;; L2 — registration
;;; ---------------------------------------------------------------------------

(defn predictor-registry
  "Build an immutable, lexically ordered predictor registry.

   Duplicate or blank ids are configuration errors, never last-write-wins."
  [predictors]
  (if-not (sequential? predictors)
    (r/err :predict/invalid-predictors {:predictors predictors})
    (loop [remaining (seq predictors)
           indexed (sorted-map)]
      (if-let [predictor (first remaining)]
        (if-not (satisfies? action-source/IMovePredictor predictor)
          (r/err :predict/invalid-predictor {:predictor predictor})
          (let [id (r/rescue nil (action-source/predictor-id predictor))]
            (cond
              (or (not (string? id)) (str/blank? id))
              (r/err :predict/invalid-predictor-id {:predictor-id id})

              (contains? indexed id)
              (r/err :predict/duplicate-predictor-id {:predictor-id id})

              :else
              (recur (next remaining) (assoc indexed id predictor)))))
        (r/ok indexed)))))

(defrecord CompositePredictor [id registry objective-keys]
  action-source/IMovePredictor
  (predictor-id [_] id)
  (predict-delta [_ action]
    (let [estimates
          (reduce
           (fn [acc [_ predictor]]
             (let [result (r/rescue nil
                            (action-source/predict-delta predictor action))]
               (if (r/ok? result)
                 (reduce-kv
                  (fn [m k envelope]
                    (if (and (= :estimated (:predicted/status envelope))
                             (not (contains? m k)))
                      (assoc m k envelope)
                      m))
                  acc
                  (get-in result [:ok :delta/metrics]))
                 acc)))
           {}
           registry)]
      (complete-delta id objective-keys estimates))))

(defn composite-predictor
  "Fold every registered predictor in registry order; the first estimate for a
   metric wins and anything unclaimed abstains."
  [id predictors objective-keys]
  (r/let-ok [registry (predictor-registry predictors)]
    (r/ok (->CompositePredictor id registry (vec objective-keys)))))
