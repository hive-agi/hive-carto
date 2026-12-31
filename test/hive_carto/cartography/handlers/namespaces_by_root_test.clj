(ns hive-carto.cartography.handlers.namespaces-by-root-test
  "Caller namespaces split by the top directory their files live in."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.answer-rows :as ar]))

(def ^:private row-ns #(some-> (:qn %) (subs 0 (.indexOf ^String (:qn %) "/"))))

(deftest splits-src-and-test
  (let [rows [{:qn "a.core/f" :file "/r/src/a/core.clj"}
              {:qn "a.core-test/t" :file "/r/test/a/core_test.clj"}
              {:qn "a.util/g" :file "src/a/util.clj"}]]
    (is (= {"src" ["a.core" "a.util"] "test" ["a.core-test"]}
           (ar/namespaces-by-root "/r/" row-ns rows ["a.util" "a.core" "a.core-test"])))))

(deftest root-level-outside-and-fileless
  (let [rows [{:qn "x/f" :file "/r/build.clj"}
              {:qn "y/f" :file "/elsewhere/y.clj"}
              {:qn "z/f"}]]
    (is (= {"." ["x"] "other" ["y" "z"]}
           (ar/namespaces-by-root "/r" row-ns rows ["x" "y" "z"])))
    (testing "only namespaces asked for are filed"
      (is (= {"." ["x"]} (ar/namespaces-by-root "/r" row-ns rows ["x"]))))))
