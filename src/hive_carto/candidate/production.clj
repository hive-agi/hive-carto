;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.production
  "Concrete lifecycle adapters: real Carto reprojection, the real verification
   ladder, and the real objective evaluator.

   The coordinator in hive-yggdrasil-storage sequences the seal/reproject/verify
   stages through the ports declared in `hive-contracts.candidate.lifecycle`.
   Injected doubles prove that sequencing; they cannot prove that a candidate
   world can actually be reprojected. These adapters close that gap by driving
   the production subsystems: `scan/scan-files!` rebuilds the Carto projection,
   `rungs/run-ladder` runs the registered verifiers, and `objective/evaluate`
   produces the source-bound objective vector.

   Stratified: pure projections first, then the narrow effect observations, then
   the port records that compose them. Every ref is derived from an observation
   of real state, and an unobservable stage abstains rather than inventing one."
  (:require [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.candidate.objective :as objective]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-contracts.candidate.lifecycle :as cl]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]))

;;; ---------------------------------------------------------------------------
;;; L0 — pure projections
;;; ---------------------------------------------------------------------------

(def ^:private rung-status
  "Ladder status -> honest assurance verdict. A skipped rung verified nothing,
   so it abstains; it never reads as clean."
  {:ok :verified :fail :refuted :skip :abstain})

(defn ladder->rungs
  "Project a LadderReport's entries into {tier-key VerificationRung}. The
   evidence hash is taken over the whole report entry, so a rung's verdict
   cannot be separated from what produced it."
  [report]
  (reduce
   (fn [acc {:keys [key status] :as entry}]
     (let [verdict (get rung-status status :abstain)]
       (assoc acc key
              (cond-> {:rung/status verdict
                       :rung/evidence-hash (world/sha256 entry)}
                (not= :verified verdict)
                (assoc :rung/reason (if (= :fail status)
                                      :rung/failed
                                      :rung/not-run))))))
   {}
   (:reports report)))

(defn rungs->transition
  "A transition is verified only when some rung discharged and none refuted —
   the ladder's own honest-clean rule, restated over projected rungs."
  [rungs]
  (let [verdicts (map :rung/status (vals rungs))]
    (cond
      (some #{:refuted} verdicts) :refuted
      (some #{:verified} verdicts) :verified
      :else :unknown)))

(defn assurance-for
  "Independent assurance across the four dimensions. Only `transition` is
   evidenced by the ladder and only `path` by the path witness; goal and
   optimality stay unknown until their own evidence exists. A refuted
   transition never leaves the other dimensions looking clean.

   Optimality is not a verdict enum like the others: an optimum is :bounded or
   :global, and a heuristic search has neither."
  [rungs path-status]
  (let [transition (rungs->transition rungs)]
    {:transition transition
     :path (case path-status
             :verified (if (= :verified transition) :verified :unknown)
             :refuted :refuted
             :unknown)
     :goal :unknown
     :optimality :unknown}))

(defn snapshot-ref
  "Build a SnapshotRef from an observation of real state."
  [system id hash lineage as-of]
  {:snapshot/system system
   :snapshot/id id
   :snapshot/hash hash
   :snapshot/lineage lineage
   :snapshot/as-of as-of})

;;; ---------------------------------------------------------------------------
;;; L1 — narrow effect observations
;;; ---------------------------------------------------------------------------

(defn- git
  "Run one read-only git command in `dir`. nil when the command fails OR the
   directory cannot be entered, so an absent repository degrades to an explicit
   absence rather than a throw."
  [dir & args]
  (r/rescue nil
            (let [{:keys [exit out]} (apply shell/sh (concat args [:dir dir]))]
              (when (zero? exit)
                (str/trim out)))))

(defn observe-source
  "Observe the source territory: exact commit, branch and commit instant, plus
   the tree hash so uncommitted work cannot masquerade as the commit."
  [dir]
  (let [rev (git dir "git" "rev-parse" "HEAD")]
    (when rev
      {:rev rev
       :branch (or (git dir "git" "rev-parse" "--abbrev-ref" "HEAD") "detached")
       :as-of (or (git dir "git" "log" "-1" "--format=%cI") rev)
       :tree (or (git dir "git" "rev-parse" "HEAD^{tree}") rev)
       :dirty? (boolean (seq (or (git dir "git" "status" "--porcelain") "")))})))

(defn observe-carto
  "Rebuild the Carto projection for `files` under `scope`. This is the real
   reprojection; the returned digest is over the scan outcome, so a projection
   that indexed different content cannot share a hash.

   Refuses BEFORE scanning when no host supplies the slots the index write goes
   through. Without a provider the scan still answers an empty `:errors` over an
   index it never wrote, and the digest is then taken over zeros — two different
   unrebuilt projections would compare as reproduced.

   Carries the scan's `:warnings` (e.g. the 'forms indexed but 0 edges' silent
   rescan edge gap) instead of dropping them, and FOLDS them into the digest so
   a DEGRADED scan cannot share a hash with a healthy one. A degradation must be
   visible to the seal, never laundered into a clean-looking reproduction."
  [scope files]
  (let [absent (slots/missing [:query :transact!])]
    (if (seq absent)
      {:outcome  nil
       :digest   nil
       :errors   [{:error   :carto/no-provider
                   :missing (vec (sort absent))
                   :scope   scope}]
       :warnings []}
      (let [outcome  (scan/scan-files! {:scope scope :files (vec (sort files))})
            warnings (vec (:warnings outcome))]
        {:outcome  outcome
         :digest   (world/sha256 {:scope         scope
                                  :files         (vec (sort files))
                                  :snippets      (:snippets outcome)
                                  :edges         (:edges outcome)
                                  :updated-files (:updated-files outcome)
                                  :warnings      warnings})
         :errors   (:errors outcome)
         :warnings warnings}))))

(defn observe-aa-head
  "Observe the Action Algebra head commit, or nil for an unborn log."
  []
  (when-let [head (store/head-commit)]
    {:id (:commit/id head)
     :timestamp (:commit/timestamp head)}))

;;; ---------------------------------------------------------------------------
;;; L2 — port adapters
;;; ---------------------------------------------------------------------------

(defn- touched-files
  "Files the overlay receipt reports as changed."
  [overlay-receipt]
  (->> (or (:receipt/files overlay-receipt)
           (:overlay/files overlay-receipt)
           [])
       (filter string?)
       vec))

(defrecord CartoReprojector [scope dir]
  cl/IWorldReprojector
  (reproject-world! [_ {:candidate/keys [base-world path-hash overlay-receipt]}]
    (let [files (touched-files overlay-receipt)
          src   (observe-source dir)]
      (cond
        (nil? src)
        (r/err :reproject/source-unobservable {:dir dir})

        (empty? files)
        (r/err :reproject/no-touched-files
               {:overlay-receipt-id (:receipt/id overlay-receipt)})

        :else
        (let [carto (observe-carto scope files)]
          (cond
            (seq (:errors carto))
            (r/err :reproject/carto-failed {:errors (:errors carto)})

            ;; A degraded scan (e.g. forms indexed but 0 call-graph edges) is
            ;; not a valid reproduction basis: the structural ladder would
            ;; verify a graph the index never rebuilt. Refuse rather than seal a
            ;; clean-looking ref over a degraded index (fail-open principle).
            (seq (:warnings carto))
            (r/err :reproject/carto-degraded {:warnings (:warnings carto)})

            :else
            (let [aa (observe-aa-head)]
              (if (nil? aa)
                (r/err :reproject/action-algebra-unborn {:scope scope})
                (r/ok
                 {:reprojection/base-world-hash (:world/hash base-world)
                  :reprojection/path-hash path-hash
                  :reprojection/source
                  (snapshot-ref :source dir (world/sha256 src)
                                (:branch src) (:as-of src))
                  :reprojection/carto
                  (snapshot-ref :carto scope (:digest carto)
                                scope (:as-of src))
                  :reprojection/action-algebra
                  (snapshot-ref :action-algebra (:id aa)
                                (world/sha256 aa)
                                "HEAD"
                                (str (:timestamp aa)))})))))))))

(defrecord LadderVerifier [scope paths]
  cl/ICandidateVerifier
  (verify-candidate! [_ {:candidate/keys [world path-hash path]}]
    (let [report (rungs/run-ladder {:scope scope :paths (vec (sort paths))})
          rungs* (ladder->rungs report)]
      (if (empty? rungs*)
        (r/err :verify/empty-ladder {:scope scope})
        (let [path-status (or (:path/status path) :unknown)
              assurance   (assurance-for rungs* path-status)]
          (r/ok
           {:verification/world-hash (:world/hash world)
            :verification/path-hash path-hash
            :verification/rungs rungs*
            :verification/assurance assurance
            :verification/assurance-evidence
            (cond-> {:transition (world/sha256 rungs*)}
              (not= :unknown (:assurance/path assurance))
              (assoc :path path-hash))}))))))

(defrecord CartoObjectiveEvaluator [graph assignment config evidence]
  cl/IObjectiveEvaluator
  (evaluate-objectives! [_ {:candidate/keys [world]}]
    (let [result (objective/evaluate world graph assignment config evidence)]
      (if (r/err? result)
        result
        (r/ok {:objectives/world-hash (:world/hash world)
               :objectives/vector (:objective/vector (:ok result))})))))

;;; ---------------------------------------------------------------------------
;;; Composition
;;; ---------------------------------------------------------------------------

(defn production-ports
  "The concrete port set for one preview run. `projection-builders` stays a map
   so an absent optional projection is an explicit empty set, not a nil port."
  [{:keys [scope dir paths graph assignment config evidence projection-builders]}]
  {:reprojector (->CartoReprojector scope dir)
   :verifier (->LadderVerifier scope paths)
   :objective-evaluator
   (->CartoObjectiveEvaluator graph assignment config evidence)
   :projection-builders (or projection-builders {})})
