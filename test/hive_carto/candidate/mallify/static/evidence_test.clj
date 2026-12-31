;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.evidence-test
  "Static inference as a second evidence source behind one install path.

   The point of the seam is that everything downstream of the action —
   planning, the law gate, the patch, the inverse — cannot tell the two
   evidence kinds apart. What differs is only where the Action came from, and
   what had to happen first to get it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.candidate.mallify.boundary :as boundary]
            [hive-carto.candidate.mallify.core :as core]
            [hive-carto.candidate.mallify.static.evidence :as ev]
            [hive-dsl.result :as r]))

(def ^:private stub-contracts
  '{demo.orders/resolution [:=> [:cat :any] [:enum :applied]]})

(defn- rows [& qns]
  (mapv (fn [q] {:density/qn q :density/provenance :none :density/file "x.clj"}) qns))

(defn- ok-plan-fn [seen]
  (fn [action ctx]
    (swap! seen conj {:action action :ctx ctx})
    (r/ok {:patch :the-patch :inverse :the-inverse
           :reversible? true :law {:ok? true}})))

(deftest static_evidence_becomes_an_installable_action
  (let [out (ev/actions ["root"] ["demo.orders/resolution" "demo.orders/absent"]
                        {:contracts-fn (constantly stub-contracts)})
        act (get-in out [:infer/actions "demo.orders/resolution"])]
    (is (= :action/install-contract (:adt/variant act)))
    (is (= '[:=> [:cat :any] [:enum :applied]] (:schema act)))
    (testing "carrying static provenance, which discharges no tier on its own"
      (is (= :inferred-static (get-in act [:provenance :provenance/kind])))
      (is (= :none (get contract/max-discharge-tier :inferred-static))))
    (testing "and a target it derived nothing for abstains rather than vanishing"
      (is (= ev/abstain-reason
             (get-in out [:infer/abstained "demo.orders/absent" :reason]))))))

(deftest the_evidence_seam_is_what_varies_and_planning_is_not
  (let [seen (atom [])
        rep  (core/mallify-plan
              {:queue (rows "demo.orders/resolution")
               :ctx-fn (constantly {:contract/target {:status :ok}})
               :plan-fn (ok-plan-fn seen)
               :actions-fn (ev/actions-fn ["root"] {:contracts-fn (constantly stub-contracts)})})]
    (is (= 1 (count (:mallify/planned rep))))
    (is (= :the-patch (:mallify/patch (first (:mallify/planned rep)))))
    (is (= :the-inverse (:mallify/inverse (first (:mallify/planned rep)))))
    (testing "the plan collaborator saw an ordinary install-contract action"
      (is (= :action/install-contract (get-in (first @seen) [:action :adt/variant]))))))

(deftest the_default_evidence_source_is_unchanged
  (testing "no actions-fn means observed calls, and an unexercised target says so"
    (let [rep (core/mallify-plan
               {:queue (rows "demo.orders/never-called")
                :ctx-fn (constantly {})
                :plan-fn (ok-plan-fn (atom []))})]
      (is (= {:reason :no-calls}
             (get (:mallify/abstained rep) "demo.orders/never-called"))))))

(deftest static_mode_consults_no_workload_and_no_purity_gate
  (testing "a nil workload is fine because nothing is wrapped or invoked"
    (let [rep (boundary/mallify!
               {:queue (rows "demo.orders/resolution")
                :evidence :static
                :workload nil
                :actions-fn (ev/actions-fn ["root"] {:contracts-fn (constantly stub-contracts)})
                :ctx-fn (constantly {:contract/target {:status :ok}})
                :plan-fn (ok-plan-fn (atom []))})]
      (is (= :static (:mallify/evidence rep)))
      (is (nil? (:mallify/workload-error rep)))
      (is (= 1 (count (:mallify/planned rep))))))
  (testing "the report says which evidence produced it"
    (let [rep (boundary/mallify!
               {:queue (rows "demo.orders/resolution")
                :workload nil
                :ctx-fn (constantly {})
                :plan-fn (ok-plan-fn (atom []))})]
      (is (= :runtime (:mallify/evidence rep))))))
