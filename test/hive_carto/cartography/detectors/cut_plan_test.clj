;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cut-plan-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.derive :as derive]
            [hive-carto.artisan.action-algebra.stage-name :as stage-name]
            [hive-carto.cartography.detectors.complexity :as complexity]
            [hive-carto.cartography.detectors.cut-plan :as cut-plan]
            [hive-carto.cartography.handlers.refactor-queue :as queue]
            [rewrite-clj.zip :as z]))

(def ^:private flat-source
  "(defn boot! []
  (register! :a
   {:name \"a\"
    :doc  \"first\"})
  (register! :b
   {:name \"b\"
    :doc  \"second\"})
  (register! :c
   {:name \"c\"
    :doc  \"third\"})
  (register! :d
   {:name \"d\"
    :doc  \"fourth\"})
  :ok)")

(def ^:private deep-source
  "(defn handle [x]
  (let [a (inc x)]
    (if (pos? a)
      (when-let [b (get x a)]
        (let [c (inc b)]
          (if (odd? c)
            (when c (let [d c] (if d (str d) :none)))
            :even)))
      :neg)))")

(defn- sexpr [s] (some-> s z/of-string z/sexpr))

(deftest range-cut-lifts-contiguous-body-forms
  (let [source "(defn flow [x]\n  (println x)\n  (swap! st inc)\n  (inc x))"
        {:keys [ok]} (derive/extract-stage-bodies {:source source :cut-point [3] :cut-end 4})]
    (is (= "println-and-1-more" (:stage-name ok)))
    (is (= 2 (:lifted-lines ok)))
    (is (= '(defn- println-and-1-more [x] (println x) (swap! st inc)) (sexpr (:helper-body ok))))
    (is (= '(defn flow [x] (println-and-1-more x) (inc x)) (sexpr (:proposed ok))))))

(deftest range-cut-refuses-non-body-siblings
  (doseq [[label source path end reason]
          [["call arguments" "(defn flow [x] (+ (inc x) (dec x)))" [3 1] 2 :unsupported-cut-point]
           ["end before start" "(defn flow [x] (a) (b) (c))" [4] 3 :invalid-cut-point]
           ["end out of range" "(defn flow [x] (a) (b))" [3] 9 :invalid-cut-point]]]
    (testing label
      (is (= reason (:error (derive/extract-stage-bodies {:source source :cut-point path :cut-end end})))))))

(deftest stages-apply-in-order-with-distinct-names
  (let [source "(defn flow [x]\n  (println x)\n  (println x)\n  (let [a (inc x)]\n    (if (pos? a) a x)))"
        {:keys [ok]} (derive/extract-stages-bodies {:source source
                                                    :cuts [{:cut-point [3]} {:cut-point [4]}]})
        names (map :stage-name (:stages ok))]
    (is (= 2 (count names)))
    (is (apply distinct? names))
    (is (not (str/includes? (:proposed ok) "(println x)")) "the lifted forms are replaced")
    (is (every? #(str/includes? (:proposed ok) %) names))))

(deftest stage-names-come-from-the-cut
  (is (= "pos-branch" (stage-name/derive-name '[(if (pos? a) a b)])))
  (is (= "total" (stage-name/derive-name '[(let [total (+ a b)] total)])))
  (is (= "register-try!" (stage-name/derive-name '[(register! :try {:a 1})])))
  (is (= "fetch-user-and-2-more" (stage-name/derive-name '[(fetch :user) (a) (b)])))
  (is (nil? (stage-name/derive-name '[x])))
  (testing "a taken name falls through to -stage, then the fallback"
    (is (= "total-stage" (stage-name/pick-name "total" "f-stage" #{"total"})))
    (is (= "inc-stage" (stage-name/pick-name "inc" "f-stage" #{})) "a clojure.core name is taken")
    (is (= "f-stage" (stage-name/pick-name "inc" "f-stage" #{"inc-stage"})))
    (is (= "f-stage-2" (stage-name/pick-name nil "f-stage" #{"f-stage"})))))

(deftest nested-plan-brings-nesting-under-budget
  (let [thresholds (assoc complexity/default-thresholds :nesting-depth 3)
        {:keys [ok]} (cut-plan/plan deep-source thresholds)]
    (is (= :nested (:shape ok)))
    (is (> (:nesting-depth (:before ok)) 3))
    (is (<= (:nesting-depth (:after ok)) 3))
    (is (every? #(<= (:nesting-depth %) 3) (:stages ok)) (pr-str (:stages ok)))
    (is (false? (:low-value? ok)))
    (is (not-any? #(str/ends-with? % "handle-stage") (map :stage-name (:stages ok))))))

(deftest flat-plan-splits-a-long-body-into-runs
  (let [thresholds (assoc complexity/default-thresholds :body-loc 8)
        {:keys [ok]} (cut-plan/plan flat-source thresholds)]
    (is (= :flat (:shape ok)))
    (is (< 1 (count (:cuts ok))) (pr-str ok))
    (is (some :cut-end (:cuts ok)) "range cuts")
    (is (<= (:body-loc (:after ok)) 8))
    (is (false? (:low-value? ok)))
    (is (every? #(str/starts-with? % "register") (map :stage-name (:stages ok))))))

(deftest low-value-means-over-budget-and-under-two-levels-gained
  (let [t (assoc complexity/default-thresholds :nesting-depth 3 :body-loc 40)]
    (is (true? (cut-plan/low-value? {:nesting-depth 9 :body-loc 50} {:nesting-depth 8 :body-loc 45} t)))
    (is (false? (cut-plan/low-value? {:nesting-depth 9 :body-loc 50} {:nesting-depth 7 :body-loc 45} t)))
    (is (false? (cut-plan/low-value? {:nesting-depth 4 :body-loc 50} {:nesting-depth 3 :body-loc 40} t)))))

(deftest the-queue-row-surfaces-the-plan-measure
  (is (= {:status "ok" :verdict-id "v" :stage-names ["a" "b"] :low-value? true
          :before {:nesting-depth 9 :body-loc 90} :after {:nesting-depth 8 :body-loc 80} :lifted-lines 10}
         (queue/plan-outcome {:action_plan "ok" :verdict-id "v" :stage-names ["a" "b"]
                              :cut-plan {:shape :nested :low-value? true :lifted-lines 10
                                         :before {:nesting-depth 9 :body-loc 90}
                                         :after {:nesting-depth 8 :body-loc 80}}}))))

(deftest plan-refuses-what-it-cannot-cut
  (is (= :cut-point/none-accepted (:error (cut-plan/plan "(defn f [x] x)"))))
  (is (= :source/not-a-defn (:error (cut-plan/plan "(def x 1)"))))
  (is (= :source/unreadable (:error (cut-plan/plan "(defn f [x")))))

(deftest shape-dispatch-is-an-open-set
  (is (= #{:flat :nested} (set (filter #{:flat :nested} (keys (methods cut-plan/plan-cuts))))))
  (is (= :flat (cut-plan/body-shape flat-source complexity/default-thresholds)))
  (is (= :nested (cut-plan/body-shape deep-source (assoc complexity/default-thresholds :nesting-depth 3)))))
