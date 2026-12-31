;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.rewrite-explain-test
  "CARTO-REWRITE-EXPLAIN: a zero-hit rewrite
   explains its near-misses — arity, namespace spelling, literal symbol."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.carto-editing.rewrite :as rw]
            [hive-carto.carto-editing.rewrite-explain :as explain]))

(defn reasons
  "Reason, expected and actual of each near-miss of `pattern` inside `form`."
  [[pattern form]]
  (mapv (juxt :reason :expected :actual) (explain/near-misses pattern form)))

(deftrifecta near-miss-reasons
  reasons
  {:golden-path "test/golden/carto_editing/rewrite-explain-near-misses.edn"
   :cases {:card-arity   ['(st/deftrifecta-from-schema sym ?opts)
                          '(st/deftrifecta-from-schema my-test Schema {:num-tests 5})]
           :alias        ['(st/deftrifecta ?n ?f ?opts)
                          '(hive-test.trifecta/deftrifecta x f {})]
           :literal      ['(swap! a ?f)
                          '(swap! state inc)]
           :segment-ok   ['(foo ?&xs) '(foo 1 2 3)]
           :match        ['(foo ?x) '(foo 1)]
           :other-head   ['(foo ?x) '(bar 1 2)]
           :nested       ['(foo ?x) '(defn g [] (foo 1 2))]}
   :gen (gen/fmap (fn [n] ['(foo ?x) (apply list 'foo (range n))])
                  (gen/choose 2 6))
   :pred (fn [rs] (= :arity-mismatch (ffirst rs)))
   :num-tests 30
   :mutations [["drop-misses" (fn [_] [])]
               ["wrong-reason" (fn [_] [[:literal-symbol 2 3]])]]})

(deftest explain-rides-a-zero-hit-preview
  (testing "apply-edit-script! with :explain? reports near-misses on 0 hits"
    (let [f (doto (java.io.File/createTempFile "rewrite-explain" ".clj")
              (spit "(ns x.y)\n(defn g [] (swap! state inc))\n"))]
      (try
        (let [spec {:where {:pattern '(swap! a ?f) :paths [(.getAbsolutePath f)]}
                    :to '(reset! a ?f)}
              res  (rw/apply-edit-script! spec {:root (.getParent f)
                                                :preview? true :explain? true})
              miss (-> res :explain first :near-misses first)]
          (is (zero? (:total-replacements res)))
          (is (= (.getAbsolutePath f) (-> res :explain first :file)))
          (is (= :literal-symbol (:reason miss)))
          (is (= 2 (:line miss)))
          (is (string? (:hint miss))))
        (finally (io/delete-file f true)))))
  (testing "without :explain? the plan carries no :explain"
    (let [f (doto (java.io.File/createTempFile "rewrite-explain" ".clj")
              (spit "(ns x.y)\n(defn g [] (swap! state inc))\n"))]
      (try
        (is (not (contains? (rw/apply-edit-script!
                             {:where {:pattern '(swap! a ?f) :paths [(.getAbsolutePath f)]}
                              :to '(reset! a ?f)}
                             {:root (.getParent f) :preview? true})
                            :explain)))
        (finally (io/delete-file f true))))))
