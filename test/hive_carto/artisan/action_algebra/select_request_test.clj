;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.select-request-test
  "Table tests for the small shared pieces the complexity proposals stand on:
   `sole` (exactly-one selection), `action-plan-request` (the one request
   envelope) and `defn-loc?` (the one defn-head predicate)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.defn-form :as defn-form]
            [hive-carto.artisan.action-algebra.request :as request]
            [hive-carto.artisan.action-algebra.select :as select]
            [rewrite-clj.zip :as z]
            [malli.core :as m]
            [hive-carto.artisan.action-algebra.zip :as zip]))

(deftest sole-table
  (doseq [[label xs expect] [["empty"            []              nil]
                             ["nil"              nil             nil]
                             ["one element"      [:a]            :a]
                             ["one falsey value" [false]         false]
                             ["two elements"     [:a :b]         nil]
                             ["many elements"    (range 10)      nil]]]
    (testing label
      (is (= expect (select/sole xs)))))
  (testing "an infinite sequence is not realised past the second element"
    (is (nil? (select/sole (iterate inc 0))))))

(deftest action-plan-request-table
  (doseq [[label args expect]
          [["unscoped verb fields"
            ["extract-stage" "demo/f" {:cut-point [3 2]}]
            {:command "action_plan" :verb "extract-stage" :qn "demo/f" :cut-point [3 2]}]
           ["scoped"
            ["extract-stage" "demo/f" "demo" {:cut-point [3]}]
            {:command "action_plan" :verb "extract-stage" :qn "demo/f" :scope "demo"
             :cut-point [3]}]
           ["nil scope is absent, not nil"
            ["split-rebound-symbol" "demo/f" nil {:symbol "s"}]
            {:command "action_plan" :verb "split-rebound-symbol" :qn "demo/f" :symbol "s"}]
           ["envelope wins a colliding field"
            ["extract-stage" "demo/f" {:verb "other" :qn "x"}]
            {:command "action_plan" :verb "extract-stage" :qn "demo/f"}]]]
    (testing label
      (is (= expect (apply request/action-plan-request args))))))

(deftest defn-loc-table
  (doseq [[label source expect] [["defn"             "(defn f [x] x)"                 true]
                                 ["defn-"            "(defn- f [x] x)"                true]
                                 ["qualified defn"   "(clojure.core/defn f [x] x)"   true]
                                 ["qualified defn-"  "(clojure.core/defn- f [x] x)"  true]
                                 ["other ns defn"    "(s/defn f [x] x)"               false]
                                 ["other ns defn-"   "(schema.core/defn- f [x] x)"    false]
                                 ["def"              "(def f 1)"                      false]
                                 ["vector"           "[defn f]"                       false]
                                 ["symbol"           "defn"                           false]]]
    (testing label
      (is (= expect (defn-form/defn-loc? (z/of-string source)))))))

(deftest arities-table
  (let [shape (fn [source]
                (mapv (fn [{:keys [path arglist body]}]
                        {:path path
                         :arglist (z/string arglist)
                         :body (mapv (fn [b] [(:path b) (z/string (:loc b))]) body)})
                      (defn-form/arities (z/of-string source))))]
    (doseq [[label source expect]
            [["single arity"
              "(defn f \"doc\" [x] (println x) x)"
              [{:path [] :arglist "[x]" :body [[[4] "(println x)"] [[5] "x"]]}]]
             ["tagged arglist is unwrapped"
              "(defn f ^String [x] (str x))"
              [{:path [] :arglist "[x]" :body [[[3] "(str x)"]]}]]
             ["multi arity, one tagged"
              "(defn f (^String [x] x) ([x y] y))"
              [{:path [2] :arglist "[x]" :body [[[2 1] "x"]]}
               {:path [3] :arglist "[x y]" :body [[[3 1] "y"]]}]]
             ["condition map and discarded forms are not body"
              "(defn f [x] {:pre [x]} #_(old x) (str x))"
              [{:path [] :arglist "[x]" :body [[[5] "(str x)"]]}]]
             ["a lone map is the body, not a condition map"
              "(defn f [x] {:a x})"
              [{:path [] :arglist "[x]" :body [[[3] "{:a x}"]]}]]
             ["not a defn" "(def f 1)" []]]]
      (testing label
        (is (= expect (shape source)))))))

(deftest arities-answers-exactly-the-arity-keys
  (let [arities (defn-form/arities (z/of-string "(defn f ([x] x) ([x y] y))"))]
    (is (= [#{:loc :path :arglist :body} #{:loc :path :arglist :body}]
           (mapv (comp set keys) arities)))
    (is (every? #(m/validate defn-form/Arity %) arities))
    (is (not (m/validate defn-form/Arity (assoc (first arities) :arglist-path [2 0]))))))

(deftest loc-schema-accepts-plain-and-tracked-zippers
  (doseq [[label value expect]
          [["plain zipper"   (z/of-string "(defn f [x] x)")                         true]
           ["tracked zipper" (z/of-string "(defn f [x] x)" {:track-position? true}) true]
           ["moved tracked"  (z/down (z/of-string "(f x)" {:track-position? true}))  true]
           ["plain vector"   [1 2]                                                  false]
           ["plain map"      {:node 1}                                              false]
           ["nil"            nil                                                    false]]]
    (testing label
      (is (= expect (m/validate zip/Loc value))))))
