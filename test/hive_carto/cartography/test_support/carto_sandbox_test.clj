;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.carto-sandbox-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.carto-sandbox :as sut]
            [hive-carto.runtime.ports :as runtime-ports]
            [hive-schemas.test :as hst]
            [malli.core :as m]))

(def generated-tree-schema
  [:map {:closed true}
   ["src/example/core.clj" :string]
   ["src/example/util.cljc" {:optional true} :string]
   ["resources/empty" {:optional true} :nil]])

(hst/deftrifecta-from-schema canonical-tree-value
  hive-carto.cartography.test-support.carto-sandbox/canonical-tree
  {:in generated-tree-schema
   :out generated-tree-schema
   :rel =
   :contract true
   :mutation true
   :num-tests 25
   :n-cases 5})

(hst/deftrifecta-predicate operation-result-value
  hive-carto.cartography.test-support.carto-sandbox/operation-result?
  {:schema sut/OperationResult
   :num-tests 25
   :n-cases 5})

(defn- edge-count []
  (long
   (or (slots/query :carto
                    '[:find (count ?e) .
                      :where [?e :kg-edge/id ?id]])
       0)))

(deftest declarative-roots-git-slot-and-teardown
  (let [dirs*        (atom nil)
        ports-before (runtime-ports/snapshot)
        result
        (sut/run!
         {:tree {"src/demo/core.clj" "(ns demo.core)\n(defn answer [] 42)\n"}
          :git :clean
          :extra-roots {:target {:tree {} :git :init}}}
         (fn [{:keys [root roots file]}]
           (reset! dirs* [root (:target roots)])
           (let [before (edge-count)]
             (spit (file "generated.txt") "generated\n")
             (slots/transact!
              :carto
              [{:kg-edge/id "carto-sandbox-test-edge"
                :kg-edge/from "demo.core/answer"
                :kg-edge/to "demo.target/use"
                :kg-edge/relation :depends-on}])
             {:edges-before before
              :edges-after (edge-count)})))]
    (testing "operation sees a fresh fixture-owned slot"
      (is (= :ok (:status result)) (pr-str result))
      (is (= {:edges-before 0 :edges-after 1} (:value result)))
      (is (= 1 (get-in result [:fixture :slot-edge-count]))))
    (testing "tree and git state are assertion data"
      (is (= "generated\n"
             (get-in result [:fixture :trees :primary "generated.txt"])))
      (is (= "(ns demo.core)\n(defn answer [] 42)\n"
             (get-in result [:fixture :trees :primary "src/demo/core.clj"])))
      (is (true? (get-in result [:fixture :git :primary :head?])))
      (is (false? (get-in result [:fixture :git :primary :clean?])))
      (is (false? (get-in result [:fixture :git :target :head?]))))
    (testing "all owned resources are gone and runtime ports are restored"
      (is (every? true? (vals (:teardown result))))
      (is (every? #(not (.exists (io/file %))) @dirs*))
      (is (= ports-before (runtime-ports/snapshot))))
    (is (m/validate sut/OperationResult result)
        (pr-str (m/explain sut/OperationResult result)))))

(deftest operation-failure-is-data-and-still-tears-down
  (let [root*  (atom nil)
        result (sut/run! {:tree {"a.txt" "a"}}
                         (fn [{:keys [root]}]
                           (reset! root* root)
                           (throw (ex-info "operation boom" {:reason :test}))))]
    (is (= :error (:status result)))
    (is (= :operation (get-in result [:error :phase])))
    (is (= {:reason :test} (get-in result [:error :data])))
    (is (every? true? (vals (:teardown result))))
    (is (not (.exists (io/file @root*))))
    (is (sut/operation-result? result))))

(deftest unsafe-tree-path-is-refused-before-materialization
  (let [called? (atom false)
        result  (sut/run! {:tree {"../escape.txt" "no"}}
                          (fn [_] (reset! called? true)))]
    (is (= :error (:status result)))
    (is (= :spec (get-in result [:error :phase])))
    (is (false? @called?))
    (is (every? true? (vals (:teardown result))))))

(deftest dirty-git-mode-has-a-baseline-and-a-working-tree-change
  (let [result (sut/run! {:tree {"tracked.txt" "baseline\n"}
                          :git :dirty}
                         (constantly :observed))
        git    (get-in result [:fixture :git :primary])]
    (is (= :ok (:status result)) (pr-str result))
    (is (true? (:repository? git)))
    (is (true? (:head? git)))
    (is (false? (:clean? git)))
    (is (some #(re-find #"\.carto-sandbox-dirty" %) (:status git)))
    (is (= "dirty\n"
           (get-in result [:fixture :trees :primary ".carto-sandbox-dirty"])))
    (is (every? true? (vals (:teardown result))))))

(deftest scratch-scan-indexes-real-files-and-writes-only-the-scratch-slot
  (let [root*  (atom nil)
        result
        (sut/run!
         {:tree {"src/demo/alpha.clj"
                 "(ns demo.alpha)\n(defn inc1 [x] (inc x))\n"
                 "src/demo/beta.clj"
                 "(ns demo.beta (:require [demo.alpha :as a]))\n(defn twice [x] (a/inc1 (a/inc1 x)))\n"}
          :scan? true}
         (fn [{:keys [root index]}]
           (reset! root* root)
           {:qns (set (keys index))
            :edges (edge-count)}))]
    (is (= :ok (:status result)) (pr-str result))
    (is (contains? (get-in result [:value :qns]) "demo.alpha/inc1"))
    (is (contains? (get-in result [:value :qns]) "demo.beta/twice"))
    (is (pos? (get-in result [:value :edges])))
    (is (nil? (get-in result [:scan :analysis :error])))
    (is (= 2 (count (get-in result [:scan :files]))))
    (is (every? true? (vals (:teardown result))))
    (is (not (.exists (io/file @root*))))))
