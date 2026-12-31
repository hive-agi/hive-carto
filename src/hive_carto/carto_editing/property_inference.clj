;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.property-inference
  "Property Inference from Observation — KG stats + provenance + runtime
   trace → propose Malli specs WITHOUT the LLM declaring them.

   U3.3 / Phase 3 / Carto Utopic Stack EPIC 20260502003335-3ac8ab9b
. LAST LEAF — completes the stack.

   Pipeline
   --------
                       ┌──────────────────────────┐
   shape-index rows ──►│                          │
   purity-taint rows ─►│   property-inference     │──► proposed-specs
   runtime snapshot ──►│   (rule registry +       │     [{:qn :proposed-spec
                       │    evidence aggregator)  │       :proposed-meta
                       └──────────────────────────┘       :confidence
                                                           :evidence :rule}]

   Each rule is a pure fn from `{:qn :shape :sigs :purity :runtime}`
   to either `nil` (not applicable) or a proposal map. Rules are
   independent; the aggregator runs all rules per qn and returns
   every non-nil proposal sorted by confidence descending.

   Confidence model
   ----------------
   - Static-only signal (analysis without observation): ≤ 0.70
   - Runtime-only signal (sample-bias risk):            ≤ 0.65
   - Static + runtime agree (corroboration):            ≤ 0.95
   - Static + runtime conflict (flag for review):       0.30

   The 0.95 ceiling mirrors runtime-trace's `MAX-RUNTIME-CONFIDENCE` —
   inferred specs never out-confidence deterministic static analysis
   (`:automated` 1.0 protocol-impls, 0.95 direct call edges).

   Composition
   -----------
   Inputs come from already-shipped detectors:
     shape-index  (U3.2 / 086b1e3)  — :sigs per qn
     purity-taint (M2.1 / 6536eb4)  — :effect-set per qn
     runtime-trace (U4.2 / 65c04c0) — :arg-shapes / :return-shapes / :calls

   Outputs apply via U1.1 refactor-tx — the caller decides whether to
   attach `:proposed-spec` as `:malli/schema` metadata or `:proposed-meta`
   as standalone metadata. property-inference is PURE: never throws,
   never touches disk, returns hive-dsl Result."
  (:require
   [hive-dsl.result :as r :refer [rescue]]))

;; =============================================================================
;; Confidence buckets
;; =============================================================================

(def ^:const STATIC-ONLY-CAP
  "Maximum confidence assignable when only static analysis fires."
  0.70)

(def ^:const RUNTIME-ONLY-CAP
  "Maximum confidence assignable when only runtime observation fires.
   Capped below STATIC-ONLY because samples are biased by usage."
  0.65)

(def ^:const CORROBORATED-CAP
  "Maximum confidence when static + runtime agree. Mirrors
   runtime-trace's MAX-RUNTIME-CONFIDENCE so proposals never
   out-confidence direct call edges."
  0.95)

(def ^:const CONFLICT-CONFIDENCE
  "Confidence when static and runtime contradict each other —
   low enough to flag for human review, non-zero so the proposal
   surfaces in the audit."
  0.30)

(defn- cap
  "Pure: lower of `x` and `ceiling`. Defensive on nils."
  [x ceiling]
  (min (double (or x 0.0)) (double ceiling)))

;; =============================================================================
;; Rule helpers
;; =============================================================================

(defn- has-sig?
  "True when sigs (set or seq) contains s."
  [sigs s]
  (contains? (or (when (set? sigs) sigs) (set sigs) #{}) s))

(defn- arg-positions
  "Pure: for a set of arg-shape vectors, return per-position shape sets
   when ALL vectors share the same arity. Returns nil otherwise.

   Example:
     #{[:keyword :map] [:keyword :map]}
       → [#{:keyword} #{:map}]
     #{[:keyword :map] [:keyword]}
       → nil   ; differing arities"
  [arg-shapes]
  (when (seq arg-shapes)
    (let [arities (set (map count arg-shapes))]
      (when (= 1 (count arities))
        (let [arity (first arities)]
          (mapv (fn [i] (set (map #(nth % i :other) arg-shapes)))
                (range arity)))))))

;; =============================================================================
;; Rules — each returns proposal map or nil
;; =============================================================================

(defn rule-result-return
  "If fn returns Result (static and/or dynamic), propose Result spec."
  [{:keys [sigs runtime]}]
  (let [static-r? (or (has-sig? sigs "fn-returning-Result")
                      (has-sig? sigs "fn-returning-Result-ok")
                      (has-sig? sigs "fn-returning-Result-err"))
        dyn-set   (some-> runtime :return-shapes set)
        dyn-r?    (boolean (and dyn-set (contains? dyn-set :Result)))
        agree?    (and static-r? dyn-r?)
        conflict? (and static-r? (seq dyn-set) (not dyn-r?))
        conf      (cond
                    agree?    CORROBORATED-CAP
                    conflict? CONFLICT-CONFIDENCE
                    static-r? STATIC-ONLY-CAP
                    dyn-r?    RUNTIME-ONLY-CAP
                    :else     0.0)]
    (when (pos? conf)
      {:proposed-spec [:=> [:cat]
                       [:or
                        [:tuple [:= :ok] :any]
                        [:tuple [:= :err] :any]]]
       :confidence    (cap conf CORROBORATED-CAP)
       :evidence      {:static  (when static-r? :fn-returning-Result)
                       :dynamic (when dyn-set {:return-shapes dyn-set})}
       :rule          :result-return})))

(defn rule-pure-leaf
  "If purity-taint reports empty :effect-set AND shape-sig fn-leaf,
   surface :pure metadata. Confidence is static-only — runtime can't
   prove purity, only refute it."
  [{:keys [sigs purity]}]
  (let [leaf? (has-sig? sigs "fn-leaf")
        eset  (or (:effect-set purity) #{})]
    (when (and leaf? (empty? eset))
      {:proposed-meta {:pure true}
       :confidence    STATIC-ONLY-CAP
       :evidence      {:static  {:fn-leaf true :effect-set #{}}
                       :dynamic nil}
       :rule          :pure-leaf})))

(defn rule-effects
  "If purity-taint reports any :effect-set, surface as :effects metadata."
  [{:keys [purity]}]
  (let [eset (or (:effect-set purity) #{})]
    (when (seq eset)
      {:proposed-meta {:effects eset}
       :confidence    STATIC-ONLY-CAP
       :evidence      {:static  {:effect-set eset}
                       :dynamic nil}
       :rule          :effects})))

(defn rule-map-builder
  "If shape-sig map-builder-fn AND runtime returns :map (not :Result),
   propose return-as-map spec."
  [{:keys [sigs runtime]}]
  (let [static?   (has-sig? sigs "map-builder-fn")
        dyn-set   (some-> runtime :return-shapes set)
        dyn-m?    (boolean (and dyn-set
                                (contains? dyn-set :map)
                                (not (contains? dyn-set :Result))))
        agree?    (and static? dyn-m?)
        conflict? (and static? (seq dyn-set) (not dyn-m?))
        conf      (cond
                    agree?    CORROBORATED-CAP
                    conflict? CONFLICT-CONFIDENCE
                    static?   STATIC-ONLY-CAP
                    dyn-m?    RUNTIME-ONLY-CAP
                    :else     0.0)]
    (when (pos? conf)
      {:proposed-spec [:=> [:cat] :map]
       :confidence    (cap conf CORROBORATED-CAP)
       :evidence      {:static  (when static? :map-builder-fn)
                       :dynamic (when dyn-set {:return-shapes dyn-set})}
       :rule          :map-builder})))

(defn rule-arg-shapes
  "If runtime arg-shapes are uniform (one shape per arg position
   across all observations), propose typed input spec.
   Runtime-only — sample-bias capped at RUNTIME-ONLY-CAP."
  [{:keys [runtime]}]
  (let [arg-shapes (some-> runtime :arg-shapes set)
        positions  (arg-positions arg-shapes)
        uniform?   (boolean (and positions (every? #(= 1 (count %)) positions)))]
    (when uniform?
      (let [arg-spec (mapv #(or (first %) :any) positions)]
        {:proposed-spec [:=> (into [:cat] arg-spec) :any]
         :confidence    RUNTIME-ONLY-CAP
         :evidence      {:static  nil
                         :dynamic {:arg-shapes arg-shapes}}
         :rule          :arg-shapes}))))

(def default-rules
  "Default rule registry. Each rule is a pure fn `ctx → proposal | nil`.
   The aggregator runs ALL rules per qn (not first-match) so a single
   defn can carry e.g. both a Result spec AND :pure metadata."
  [#'rule-result-return
   #'rule-map-builder
   #'rule-arg-shapes
   #'rule-pure-leaf
   #'rule-effects])

;; =============================================================================
;; Public API
;; =============================================================================

(defn- index-by-qn
  "Pure: build {qn → row} from a seq of rows."
  [rows]
  (into {}
        (keep (fn [r] (when-let [qn (:qn r)] [qn r])))
        rows))

(defn infer-properties
  "Pure: produce property proposals per qn.

   Inputs (all optional — empty defaults safe):
     :shape-rows     vec of {:qn :shape :sigs} (shape-index/run-fn)
     :purity-rows    vec of {:qn :effect-set ...} (purity-taint)
     :runtime-rows   vec of {:qn :arg-shapes :return-shapes :calls
                              :errors :confidence} (runtime-trace
                              snapshot->qn-shapes)
     :rules          vec of rule fns; default `default-rules`
     :min-confidence proposal floor (default 0.50)

   Returns ROK with vec of proposals sorted by confidence desc, qn,
   rule. Each proposal carries :qn :proposed-spec | :proposed-meta
   :confidence :evidence {:static :dynamic} :rule.

   Pure: never throws — failure surfaces as r/err."
  [{:keys [shape-rows purity-rows runtime-rows rules min-confidence]
    :or   {rules          default-rules
           min-confidence 0.50}}]
  (try
    (let [shapes  (index-by-qn shape-rows)
          purs    (index-by-qn purity-rows)
          runts   (index-by-qn runtime-rows)
          all-qns (sort (distinct (concat (keys shapes) (keys purs) (keys runts))))
          per-qn  (fn [qn]
                    (let [ctx {:qn      qn
                               :shape   (get shapes qn)
                               :sigs    (or (:sigs (get shapes qn)) #{})
                               :purity  (get purs qn)
                               :runtime (get runts qn)}
                          props (keep (fn [rule]
                                        (rescue nil
                                          (rule ctx)))
                                      rules)]
                      (mapv (fn [p] (assoc p :qn qn)) props)))
          all     (mapcat per-qn all-qns)
          kept    (filter #(>= (double (:confidence %))
                               (double min-confidence))
                          all)
          sorted  (vec (sort-by (juxt #(- (double (:confidence %)))
                                      :qn
                                      (comp str :rule))
                                kept))]
      (r/ok sorted))
    (catch Throwable t
      (r/err :inference-failed
             {:reason (.getMessage t)
              :class  (str (class t))}))))

(defn proposals-by-qn
  "Pure: group infer-properties output (vec) by :qn → {qn → [proposal ...]}."
  [proposals]
  (group-by :qn proposals))

(defn highest-confidence-per-qn
  "Pure: pick highest-confidence proposal per qn from infer-properties output."
  [proposals]
  (->> proposals
       (group-by :qn)
       (into {}
             (map (fn [[qn ps]]
                    [qn (apply max-key :confidence ps)])))))
