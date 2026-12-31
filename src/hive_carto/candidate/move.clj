;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.move
  "World-free enumeration value objects.

   A move is an applicable action plus its predicted objective delta. Nothing
   here carries a WorldRef, a SnapshotRef or an observation, and a predicted
   delta cannot validate as `world/ObjectiveVector`, so a prediction can never
   be read as a measurement."
  (:require [clojure.string :as str]
            [hive-carto.artisan.action-algebra.action :as aa-action]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; L0 — the sealed vocabulary
;;; ---------------------------------------------------------------------------

(def ^:private sealed-namespaces #{"world" "snapshot" "projection"})

(def ^:private sha256-pattern #"[0-9a-f]{64}")

(defn- sealed-key?
  "True of a keyword in the `world`, `snapshot` or `projection` namespace."
  [k]
  (and (keyword? k) (contains? sealed-namespaces (namespace k))))

(defn- opaque-hash?
  "True of a string that is a bare 64-hex digest."
  [x]
  (and (string? x) (some? (re-matches sha256-pattern x))))

;;; ---------------------------------------------------------------------------
;;; L0 — value objects
;;; ---------------------------------------------------------------------------

(def ProposedAction
  "Generator-friendly structural mirror of the closed AA Action algebra.
   Move construction still checks aa-action/action? at the boundary."
  [:or
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/extract-effect-to-boundary]]
    [:qn string?]
    [:effects [:set :any]]
    [:boundary-ns string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/make-pure]]
    [:qn string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/move-form]]
    [:qn string?]
    [:to-file string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/rename-symbol]]
    [:qn string?]
    [:new-name string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/inline-form]]
    [:qn string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/let-ok->fsm-pipeline]]
    [:qn string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/extract-stage]]
    [:qn string?]
    [:stage-name string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/split-rebound-symbol]]
    [:qn string?]
    [:symbol string?]
    [:helper-name string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/infer-coeffects-map]]
    [:qn string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/pipeline-stage-vector]]
    [:qn string?]
    [:stage-prefix string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/refactor-pipeline-red-green]]
    [:qn string?]]
   [:map {:closed true}
    [:adt/type [:= :Action]]
    [:adt/variant [:= :action/install-contract]]
    [:qn string?]
    [:schema vector?]
    [:provenance map?]]])

(def ^:private OriginKey
  "A qualified keyword outside every sealed namespace."
  [:and :qualified-keyword [:fn {:error/message "sealed namespace"}
                            (complement sealed-key?)]])

(def ^:private OriginScalar
  "A scalar that is not a bare 64-hex digest."
  [:or [:and [:string {:min 1}] [:fn {:error/message "opaque digest"}
                                 (complement opaque-hash?)]]
   :keyword number? :boolean])

(def MoveOrigin
  "Provider provenance carried by a move: a flat map of unsealed qualified
   keywords to scalars, or to vectors/sets of scalars.

   No nested map is representable, no key may sit in the `world`, `snapshot` or
   `projection` namespace, and no scalar may be a bare 64-hex digest. A
   `WorldRef`, a `SnapshotRef`, a `ProjectionRef` and a raw world hash are all
   therefore unrepresentable, so `:move/id` cannot become a function of any
   world."
  [:map-of OriginKey
   [:or OriginScalar [:vector OriginScalar] [:set OriginScalar]]])

(def EstimatedMetric
  "The :estimated branch of `PredictedMetric`: a number and the basis it was
   derived from. Closed, so no abstention slot rides along.

   `:incremental` names a delta computed from the moved form's own
   neighbourhood through the objective evaluator's own folds — an exact
   whole-graph delta, not an approximation of one."
  [:map {:closed true}
   [:predicted/status [:= :estimated]]
   [:predicted/value number?]
   [:predicted/basis [:enum :static-plan :rule-prior :incremental]]])

(def AbstainingMetric
  "The :abstain branch of `PredictedMetric`: a reason and no value slot at all,
   so an abstention can never be read as zero."
  [:map {:closed true}
   [:predicted/status [:= :abstain]]
   [:predicted/reason :keyword]])

(def PredictedMetric
  "One predicted objective component: `EstimatedMetric` or `AbstainingMetric`,
   tagged by `:predicted/status`. The two branches share no key but the tag."
  [:multi {:dispatch :predicted/status}
   [:estimated EstimatedMetric]
   [:abstain AbstainingMetric]])

(def PredictedDelta
  "A move's predicted effect on the named minimization objectives.

   Carries no SnapshotRef and no world. `:delta/authority` and `:delta/proof?`
   are literal-valued and no component carries `:metric/source`, so this value
   cannot validate as `world/ObjectiveVector`. `:delta/unpredicted` names the
   objectives the predictor deliberately left silent."
  [:map {:closed true}
   [:delta/version [:= 1]]
   [:delta/predictor [:string {:min 1}]]
   [:delta/metrics [:map-of :keyword PredictedMetric]]
   [:delta/unpredicted [:set :keyword]]
   [:delta/authority [:= :prediction]]
   [:delta/proof? [:= false]]])

(def CandidateMove
  "An applicable action plus its predicted objective delta.

   No world key of any kind, and `:move/origin` is a `MoveOrigin`. `:move/id`
   is a function of the move alone, so the same move reached from two prefixes
   is one move; it is the EDGE that differs, and `:edge/id` already binds both
   world hashes."
  [:map {:closed true}
   [:move/id world/Sha256]
   [:move/provider [:string {:min 1}]]
   [:move/action ProposedAction]
   [:move/origin {:optional true} MoveOrigin]
   [:move/delta PredictedDelta]])

(def Rejection
  [:map {:closed true}
   [:rejection/stage :keyword]
   [:rejection/error :keyword]
   [:rejection/provider {:optional true} [:string {:min 1}]]
   [:rejection/move-id {:optional true} world/Sha256]
   [:rejection/detail {:optional true} :any]])

(def MoveBatch
  "What one provider offers from a world: finite moves plus every refusal it
   made getting there. Nothing here carries a world."
  [:map {:closed true}
   [:batch/moves [:vector CandidateMove]]
   [:batch/rejected [:vector Rejection]]])

(def ^:private metric-valid? (m/validator PredictedMetric))
(def ^:private delta-valid? (m/validator PredictedDelta))
(def ^:private origin-valid? (m/validator MoveOrigin))
(def ^:private move-valid? (m/validator CandidateMove))

;;; ---------------------------------------------------------------------------
;;; L0 — world-freedom
;;; ---------------------------------------------------------------------------

(defn world-free?
  "True when no map anywhere inside `x` carries a `:world/*`, `:snapshot/*` or
   `:projection/*` key. A sealed world, snapshot or projection reference is
   therefore not world-free at any depth."
  [x]
  (not (boolean
        (some (fn [node]
                (and (map? node) (boolean (some sealed-key? (keys node)))))
              (tree-seq coll? seq x)))))

(defn- leaves
  [x]
  (cond
    (map? x) (mapcat leaves (vals x))
    (coll? x) (mapcat leaves x)
    :else [x]))

(defn- origin-error
  "The reason `origin` may not enter a move's identity, or nil."
  [origin]
  (cond
    (not (world-free? origin))
    [:move/world-bearing-origin {:origin origin}]

    (some opaque-hash? (leaves origin))
    [:move/opaque-hash-origin {:origin origin}]

    (not (origin-valid? origin))
    [:move/invalid-origin {:origin origin
                           :explain (m/explain MoveOrigin origin)}]))

;;; ---------------------------------------------------------------------------
;;; L0 — pure projections and constructors
;;; ---------------------------------------------------------------------------

(defn context-request
  "AA context request for one action. `:verb` drives recipe lowering, so it
   must carry the action's own variant."
  [action scope]
  (let [variant (:adt/variant action)]
    (cond-> {:qn (aa-action/primary-qn action)
             :verb variant
             :scope scope}
      (:new-name action) (assoc :new-name (:new-name action))
      (:to-file action) (assoc :to-file (:to-file action))
      (:boundary-ns action) (assoc :boundary-ns (:boundary-ns action))
      (:proposed action) (assoc :proposed (:proposed action)))))

(defn estimated
  "An estimated metric component carrying the basis it was derived from."
  [value basis]
  {:predicted/status :estimated
   :predicted/value value
   :predicted/basis basis})

(defn abstain
  "An abstaining metric component. It has no value slot, so it can never be
   misread as zero."
  [reason]
  {:predicted/status :abstain
   :predicted/reason reason})

(defn metric?
  [x]
  (metric-valid? x))

(defn predicted-delta
  "Construct and validate one predicted delta."
  [predictor metrics unpredicted]
  (let [delta {:delta/version 1
               :delta/predictor predictor
               :delta/metrics (into (sorted-map) metrics)
               :delta/unpredicted (into #{} unpredicted)
               :delta/authority :prediction
               :delta/proof? false}]
    (if (delta-valid? delta)
      (r/ok delta)
      (r/err :move/invalid-delta
             {:delta delta :explain (m/explain PredictedDelta delta)}))))

(defn abstaining-delta
  "The honest zero: every named objective explicitly unpredicted."
  [predictor objective-keys]
  (let [ks (into (sorted-set) objective-keys)]
    (predicted-delta
     predictor
     (into {} (map (fn [k] [k (abstain :requires-observation)])) ks)
     ks)))

(defn make-move
  "Construct and validate one deterministic move value.

   `:move/id` is (sha256 [provider action origin]). `origin` must be a
   `MoveOrigin` that is `world-free?` and carries no 64-hex digest, so no world
   can participate in a move's identity."
  ([provider action delta]
   (make-move provider action delta nil))
  ([provider action delta origin]
   (let [move (cond-> {:move/id (world/sha256 [provider action origin])
                       :move/provider provider
                       :move/action action
                       :move/delta delta}
                (some? origin) (assoc :move/origin origin))
         [origin-err origin-detail] (when (some? origin) (origin-error origin))]
     (cond
       (or (not (string? provider)) (str/blank? provider))
       (r/err :move/invalid-provider-id {:provider provider})

       (not (aa-action/action? action))
       (r/err :move/invalid-action {:action action})

       (some? origin-err)
       (r/err origin-err origin-detail)

       (not (delta-valid? delta))
       (r/err :move/invalid-delta
              {:delta delta :explain (m/explain PredictedDelta delta)})

       (not (world-free? move))
       (r/err :move/world-bearing-move {:move move})

       (not (move-valid? move))
       (r/err :move/invalid-move
              {:move move :explain (m/explain CandidateMove move)})

       :else
       (r/ok move)))))

;;; ---------------------------------------------------------------------------
;;; L0 — order and comparability
;;; ---------------------------------------------------------------------------

(defn estimate
  "The estimated number a move predicts for `objective`, or nil when the move
   abstains on it or leaves it unpredicted."
  [move objective]
  (let [envelope (get-in move [:move/delta :delta/metrics objective])]
    (when (and (= :estimated (:predicted/status envelope))
               (number? (:predicted/value envelope)))
      (:predicted/value envelope))))

(defn comparable?
  "True when `move` predicts an estimate for every one of `objective-keys`.

   A move that is not comparable is UNKNOWN on some axis, not worse: it may be
   ordered last, but it may never be eliminated by that order."
  [objective-keys move]
  (boolean (and (seq objective-keys)
                (every? (fn [k] (some? (estimate move k))) objective-keys))))

(defn rank-key
  "Total deterministic beam ORDER over moves for `objective-keys`. An estimated
   component sorts by its value, an abstaining or absent one sorts after every
   estimated one on that axis, and `:move/id` is the final tie-break.

   Order only. The sentinel that places an abstention last is not a comparison
   verdict; use `comparable?` / `partition-by-comparability` before any gate
   that drops moves."
  [objective-keys]
  (fn [move]
    [(mapv (fn [k]
             (if-let [v (estimate move k)]
               [0 (double v)]
               [1 0.0]))
           (vec objective-keys))
     (:move/id move)]))

(defn rank-moves
  "Moves in `rank-key` order. Deterministic for any move set."
  [objective-keys moves]
  (vec (sort-by (rank-key objective-keys) moves)))

(defn partition-by-comparability
  "Moves split into those that predict every one of `objective-keys` and those
   that do not, each in `rank-key` order.

   `:moves/incomparable` holds moves eliminated by no comparison; a budget that
   drops them must say so with its own reason and its own count."
  [objective-keys moves]
  (let [ranked (rank-moves objective-keys moves)
        {comparable true incomparable false}
        (group-by (fn [m] (comparable? objective-keys m)) ranked)]
    {:moves/comparable (vec comparable)
     :moves/incomparable (vec incomparable)}))
