;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cond-type-dispatch-test
  "Coverage for the :cond-type-dispatch detector: registry roundtrip, the
   three ladder shapes, precision guards, and the file-slicing path over an
   injected source port."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.detectors.cond-type-dispatch :as ctd]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private sources
  {:cond-instance
   "(defn render [x]
      (cond (instance? String x) x
            (instance? Long x) (str x)
            (instance? clojure.lang.Keyword x) (name x)
            :else (pr-str x)))"
   :condp-instance
   "(defn render [x]
      (condp instance? x
        String x
        Long (str x)))"
   :case-type
   "(defn render [x]
      (let [t 1]
        (case (type x)
          :a 1
          :b 2
          :c 3)))"
   :keyword-case
   "(defn render [m] (case (:kind m) :a 1 :b 2))"
   :single-instance
   "(defn render [x] (cond (instance? String x) x :else nil))"
   :mixed-subjects
   "(defn render [x y] (cond (instance? String x) x (instance? Long y) y))"})

(defn ladder-summary
  "Scenario -> the ladder fields a reviewer reads, or nil when no ladder."
  [scenario]
  (some-> (ctd/parse-cond-type (sources scenario))
          (select-keys [:pattern :subject :dispatch-fn :types
                        :has-default? :branch-count])))

(deftrifecta cond-type-ladder-recognition
  ladder-summary
  {:golden-path "test/golden/hive-carto/cond-type-dispatch-ladders.edn"
   :cases (into {} (map (juxt identity identity)) (keys sources))
   :gen (gen/elements (keys sources))
   :pred (fn [out]
           (or (nil? out)
               (and (#{:cond-instance :condp-instance :case-type} (:pattern out))
                    (symbol? (:subject out))
                    (>= (count (:types out)) 2))))
   :num-tests 30
   :mutations [["flags-keyword-case"
                (fn [_] {:pattern :case-type :subject 'm :dispatch-fn 'type
                         :types [:a :b] :has-default? false :branch-count 2})]
               ["never-fires" (constantly nil)]]})

(deftest registers-itself
  (let [entry (detectors/get-detector :cond-type-dispatch)]
    (is (some? entry))
    (is (= "cond-type-dispatch" (:name entry)))
    (is (ifn? (:run-fn entry)))))

(deftest precision-guards
  (testing "a keyword case ladder is :case-ladder's smell, not this one"
    (is (nil? (ladder-summary :keyword-case))))
  (testing "one instance? test is a guard, not a ladder"
    (is (nil? (ladder-summary :single-instance))))
  (testing "tests over different subjects are not one dispatch"
    (is (nil? (ladder-summary :mixed-subjects)))))

(deftest file-slicing-reads-each-file-once
  (let [reads (atom [])
        source (str "(ns demo.render)\n\n" (sources :cond-instance) "\n\n"
                    "(defn other [x] x)\n")
        read-source (fn [f] (swap! reads conj f) source)
        rows (ctd/entries->rows
              read-source
              [{:qn "demo.render/render" :file "/demo/render.clj" :line 3}
               {:qn "demo.render/other" :file "/demo/render.clj" :line 9}
               {:qn "demo.render/render" :file "/demo/render.clj" :line 3}])]
    (is (= ["/demo/render.clj"] @reads))
    (is (= 1 (count rows)))
    (let [row (first rows)]
      (is (= :cond-type-dispatch (:kind row)))
      (is (= "demo.render/render" (:qn row)))
      (is (= 0.8 (:confidence row)))
      (is (string? (:reason row))))))

(deftest blank-scope-yields-no-rows
  (is (= [] (ctd/run-fn {:scope "  "})))
  (is (= [] (ctd/run-fn {}))))
