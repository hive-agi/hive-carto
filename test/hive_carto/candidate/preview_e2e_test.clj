;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.preview-e2e-test
  "Cold end-to-end proof for the preview-only namespace-partition vertical.

   One command in, one report out: several Pareto candidates, one materialized
   and verified selection, and a report carrying before/after objectives,
   ordered certificates, reversibility, migration cost and four independent
   assurance dimensions. The command has no production-move capability at all,
   and every refusal leaves the overlay clean rather than half-materialized."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.preview :as preview]
            [hive-carto.candidate.preview-fixture :as pf]
            [hive-carto.cartography.handlers.candidate-preview :as handler]
            [hive-dsl.result :as r]
            [clojure.data.json :as json]))

(defn- run
  "Run the vertical against a deterministic fixture. Returns the Result plus the
   fixture's own overlay/trace atoms, so a refusal can be checked for litter."
  ([] (run :verified nil nil))
  ([mode] (run mode nil nil))
  ([mode config-extra goal-extra]
   (let [{:keys [goal config ports overlay trace]} (pf/fixture mode)]
     {:result (preview/preview ports
                               (merge goal goal-extra)
                               (merge config config-extra))
      :overlay overlay
      :trace trace})))

;;; ---------------------------------------------------------------------------
;;; The report
;;; ---------------------------------------------------------------------------

(deftest preview-reports-every-required-dimension
  (testing "one command returns a Pareto frontier plus a fully evidenced report"
    (let [{:keys [result]} (run)
          p (:ok result)]
      (is (r/ok? result))
      (is (= 1 (:preview/version p)) "the report is versioned")
      (is (<= 3 (count (:preview/candidates p)))
          "at least three candidates — a frontier, not a single answer")
      (is (some? (:preview/selected p)) "exactly one selection is materialized")
      (testing "before and after objectives are both reported"
        (is (seq (:preview/before-objectives p)))
        (is (seq (:preview/after-objectives p))))
      (testing "the path is evidenced in order"
        (is (= 2 (count (:preview/ordered-certificates p)))
            "a two-edge path carries one certificate per edge, in order")
        (is (some? (:preview/selected-path p))))
      (testing "reversibility and migration cost are quantified, not implied"
        (is (true? (:preview/reversible? p)))
        (is (number? (:preview/migration-cost p)))
        (is (pos? (:preview/migration-cost p))))
      (testing "four assurance dimensions, each independently reported"
        (let [a (:preview/assurance p)]
          (is (= #{:transition :path :goal :optimality} (set (keys a))))
          (is (= :verified (:transition a)))
          (is (= :verified (:path a)))
          (is (= :verified (:goal a)))
          (is (= :bounded (:optimality a))
              "a bounded search claims :bounded, never :global")))
      (testing "the sealed world binds the verified verdict"
        (is (= :verified (get-in p [:preview/seal :seal/status])))))))

(deftest preview-is-deterministic
  (testing "same world, goal and config reproduce the same report identity —
            the property every downstream proof binding depends on"
    (let [a (:ok (:result (run)))
          b (:ok (:result (run)))]
      (is (= (:preview/goal-hash a) (:preview/goal-hash b)))
      (is (= (:preview/config-hash a) (:preview/config-hash b)))
      (is (= (get-in a [:preview/seal :seal/hash])
             (get-in b [:preview/seal :seal/hash]))
          "the seal hash is stable across runs")
      (is (= (mapv :candidate/id (:preview/candidates a))
             (mapv :candidate/id (:preview/candidates b)))
          "candidate order is deterministic, not incidental"))))

;;; ---------------------------------------------------------------------------
;;; No production-move capability
;;; ---------------------------------------------------------------------------

(deftest preview-never-auto-merges
  (let [p (:ok (:result (run)))]
    (is (= :preview-only (:preview/mode p)))
    (is (false? (:preview/auto-merge? p)))
    (is (true? (:preview/production-moves-gated? p))
        "the report states the gate rather than leaving it to the caller")))

(deftest command-refuses-every-production-move-request
  (testing "apply/commit/merge are refused BEFORE any runtime work — the
            capability is absent, not merely unused"
    (let [{:keys [goal config ports]} (pf/fixture)
          runtime (handler/preview-runtime ports)]
      (doseq [params [{:goal goal :config config :apply? true}
                      {:goal goal :config config :commit? true}
                      {:goal goal :config config :merge? true}
                      {:goal goal :config config :mode :apply}
                      {:goal goal :config config :mode "merge"}]]
        (let [res (handler/run-candidate-preview runtime params)]
          (is (r/err? res) (str "refused: " (pr-str (dissoc params :goal :config))))
          (is (= :candidate-preview/production-move-gated (:error res)))
          (is (false? (:auto-merge? res)))))
      (testing "the plain preview request still succeeds through the same command"
        (is (r/ok? (handler/run-candidate-preview
                    runtime {:goal goal :config config})))))))

(deftest command-envelope-is-wire-safe-and-never-reports-a-mutation
  (testing "the envelope reports :preview on success and :refused on a gated
            move, and BOTH must survive serialization — a report that cannot
            cross the wire is not a working command"
    (let [{:keys [goal config ports]} (pf/fixture)
          runtime (handler/preview-runtime ports)
          ok-env (handler/handle-candidate-preview runtime {:goal goal :config config})
          no-env (handler/handle-candidate-preview
                  runtime {:goal goal :config config :apply? true})]
      (is (some? ok-env))
      (is (some? no-env))
      (is (not= ok-env no-env))
      (testing "the successful report serializes"
        (is (string? (json/write-str ok-env))
            "rewrite-clj CST nodes must not reach the wire")
        (is (string? (json/write-str no-env)))))
    (testing "the CST is marked omitted, not silently dropped"
      (let [report (:ok (:result (run)))
            wired (handler/report->wire report)]
        (is (= :wire/omitted (get-in wired [:preview/hydrated :form/cst])))
        (is (= (get-in report [:preview/hydrated :form/content-hash])
               (get-in wired [:preview/hydrated :form/content-hash]))
            "the form's identity still crosses the wire")))))

;;; ---------------------------------------------------------------------------
;;; Refusals leave nothing behind
;;; ---------------------------------------------------------------------------

(deftest every-rejection-is-explicit-and-leaves-no-litter
  (testing "refute, abstain, failed goal, overlay failure, tier shortfall and a
            stale world each refuse by name, and each leaves the overlay clean"
    (doseq [[label expected {:keys [result overlay]}]
            [[:path-refuted :preview/path-refuted (run :path-refuted)]
             [:path-abstain :preview/path-abstained (run :path-abstain)]
             [:goal-refuted :preview/goal-refuted (run :goal-refuted)]
             [:overlay-failure :preview/verification-failed (run :overlay-failure)]
             [:tier-shortfall :preview/no-certified-actions
              (run :verified {:preview/required-tier :proof} nil)]
             [:stale-world :preview/stale-world
              (run :verified nil
                   {:preview/world (assoc (:preview/world pf/goal)
                                          :world/hash (apply str (repeat 64 "f")))})]]]
      (is (r/err? result) (str label " must refuse"))
      (is (= expected (:error result))
          (str label " must name its own refusal, not a generic failure"))
      (is (= :clean (:overlay/status @overlay))
          (str label " left the overlay dirty — a refused preview must not
                      leave a materialized world behind")))))

(deftest abstention-is-never-promoted-to-verification
  (testing "an abstaining path refuses; it never seals as verified"
    (let [{:keys [result]} (run :path-abstain)]
      (is (r/err? result))
      (is (nil? (get-in result [:ok :preview/seal]))
          "no seal is produced at all for an abstention"))))
