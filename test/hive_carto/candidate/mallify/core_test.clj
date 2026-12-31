;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.core-test
  "Pure-core coverage: selection, partitioning and refusal semantics of
   mallify-plan, with ctx-fn/plan-fn stubbed at the seam (DIP) — inference
   internals are covered by infer's own suite."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.mallify.core :as sut]
            [hive-dsl.result :as r]))

(def ^:private queue
  [{:density/qn "fix.a/x" :density/contracted? false}
   {:density/qn "fix.a/y" :density/contracted? true}
   {:density/qn "fix.a/z" :density/contracted? false}])

(def ^:private x-calls
  [{:args [1] :ret 2} {:args [3] :ret 4}])

(defn- ok-plan-fn
  [seen]
  (fn [action ctx]
    (swap! seen conj {:action action :ctx ctx})
    (r/ok {:patch :the-patch :inverse :the-inverse
           :reversible? true :law {:ok? true}})))

(deftest select-targets-honors-rank-and-cap
  (is (= ["fix.a/x" "fix.a/z"] (sut/select-targets queue 5)))
  (is (= ["fix.a/x"] (sut/select-targets queue 1)))
  (is (= [] (sut/select-targets queue 0))))

(deftest mallify-plan-partitions-honestly
  (let [seen (atom [])
        rep  (sut/mallify-plan {:queue queue
                                :exercised {"fix.a/x" x-calls}
                                :world-hash "w1"
                                :ctx-fn (fn [qn] {:contract/target {:status :ready :file (str qn ".clj")}})
                                :plan-fn (ok-plan-fn seen)})]
    (testing "observed target compiles to a planned install"
      (is (= ["fix.a/x" "fix.a/z"] (:mallify/targets rep)))
      (is (= [{:mallify/qn "fix.a/x" :mallify/law-ok? true
               :mallify/reversible? true
               :mallify/provenance {:provenance/kind :inferred-runtime
                                    :provenance/samples 2
                                    :provenance/world-hash "w1"}
               :mallify/patch :the-patch
               :mallify/inverse :the-inverse}]
             (:mallify/planned rep)))
      (testing "the row records what capped it, so a consequence need not guess"
        (is (= :inferred-runtime
               (get-in rep [:mallify/planned 0 :mallify/provenance :provenance/kind]))))
      (is (= 1 (count @seen)))
      (is (some? (:action (first @seen)))))
    (testing "unobserved target abstains as :no-calls, never guessed"
      (is (= {:reason :no-calls} (get-in rep [:mallify/abstained "fix.a/z"])))
      (is (empty? (:mallify/refused rep))))))

(deftest plan-refusals-are-typed-rows
  (let [rep (sut/mallify-plan {:queue queue
                               :exercised {"fix.a/x" x-calls}
                               :ctx-fn (constantly nil)
                               :plan-fn (fn [_ _] (r/err :needs-target {:need :contract-target}))})]
    (is (empty? (:mallify/planned rep)))
    (is (= 1 (count (:mallify/refused rep))))
    (let [row (first (:mallify/refused rep))]
      (is (= "fix.a/x" (:mallify/qn row)))
      (is (= :needs-target (:error row)))))
  (testing "an ok verdict with no patch is a refusal, never a planned install"
    (let [rep (sut/mallify-plan {:queue queue
                                 :exercised {"fix.a/x" x-calls}
                                 :ctx-fn (constantly {})
                                 :plan-fn (fn [_ _] (r/ok {:patch nil
                                                           :law {:ok? true}
                                                           :patch-status {:error :needs-target}}))})
          row (first (:mallify/refused rep))]
      (is (empty? (:mallify/planned rep)))
      (is (= :mallify/no-patch (:error row)))
      (is (= {:error :needs-target} (:mallify/patch-status row)))))
  (testing "a throwing plan-fn is a typed refusal, not an exception"
    (let [rep (sut/mallify-plan {:queue queue
                                 :exercised {"fix.a/x" x-calls}
                                 :ctx-fn (constantly {})
                                 :plan-fn (fn [_ _] (throw (ex-info "boom" {})))})]
      (is (= :mallify/plan-threw (:error (first (:mallify/refused rep))))))))

(deftest purity-refusals-outrank-observation
  (let [rep (sut/mallify-plan {:queue queue
                               :exercised {"fix.a/x" x-calls}
                               :refused {"fix.a/x" (r/err :infer/effectful-subject
                                                          {:qn "fix.a/x" :reason :effectful})}
                               :ctx-fn (constantly {})
                               :plan-fn (fn [_ _] (r/ok {:patch :p :inverse :i
                                                         :reversible? true :law {:ok? true}}))})]
    (is (empty? (:mallify/planned rep)))
    (is (= :infer/effectful-subject
           (:error (get-in rep [:mallify/abstained "fix.a/x"]))))))

(deftest mixed-arity-observation-abstains
  (let [rep (sut/mallify-plan {:queue [{:density/qn "fix.a/x" :density/contracted? false}]
                               :exercised {"fix.a/x" [{:args [1] :ret 1}
                                                      {:args [1 2] :ret 3}]}
                               :ctx-fn (constantly {})
                               :plan-fn (fn [_ _] (r/ok {}))})]
    (is (empty? (:mallify/planned rep)))
    (is (= :mixed-arity (get-in rep [:mallify/abstained "fix.a/x" :reason])))))
