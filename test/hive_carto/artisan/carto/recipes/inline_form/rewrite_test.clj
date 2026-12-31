(ns hive-carto.artisan.carto.recipes.inline-form.rewrite-test
  "CARTO-INLINE-FORM-SRP slice 2: the call-site rewrite lives in its own
   namespace, and the recipe keeps `inline-call-sites` as a var alias."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.recipes.inline-form :as inline-form]
            [hive-carto.artisan.carto.recipes.inline-form.rewrite :as rewrite]))

(def ^:private variadic-arities
  [{:params ["a"] :variadic? true :rest "more" :body-text "(+ a (count more))"}])

(deftest the-rewrite-namespace-owns-the-call-site-rewrite
  (testing "single fixed arity: each argument is let-bound once"
    (is (= {:new-text "(let [x 1] (inc x))" :rewrote 1}
           (rewrite/inline-call-sites "(f 1)" "f" ["x"] "(inc x)"))))
  (testing "variadic: the rest arguments are bound as a list"
    (is (= {:new-text "(let [a 1 more (list 2 3)] (+ a (count more)))" :rewrote 1}
           (rewrite/inline-call-sites "(g 1 2 3)" "g" variadic-arities))))
  (testing "a value reference is refused, not rewritten"
    (is (= :non-call-reference
           (:error (rewrite/inline-call-sites "(map f xs)" "f" ["x"] "(inc x)"))))))

(deftest the-recipe-keeps-a-var-alias
  (is (= #'rewrite/inline-call-sites @#'inline-form/inline-call-sites)
      "the alias holds the VAR, so a redefinition in the rewrite ns is seen through it")
  (is (= (rewrite/inline-call-sites "(g 1 2 3)" "g" variadic-arities)
         (inline-form/inline-call-sites "(g 1 2 3)" "g" variadic-arities))))
