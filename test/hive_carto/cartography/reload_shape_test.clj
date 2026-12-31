;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.reload-shape-test
  "A hot reload keeps defonce holders built by the previous code. Each holder
   fixed for an earlier bug report is seeded here with a value of the
   OLD shape (or an instance of a protocol generation that no longer exists)
   and every read path is driven over it."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.carto-init :as carto-init]
            [hive-carto.cartography.admission :as adm]
            [hive-carto.cartography.scan.cljel-addon :as cljel-addon]
            [hive-carto.cartography.scan.ports :as scan-ports]
            [hive-carto.cartography.scan.render.parser :as parser]
            [hive-carto.cartography.scan.render.protocol :as render-p])
  (:import [java.util.concurrent Semaphore]))

(def ^:private lanes-var #'hive-carto.cartography.admission/lanes)

(defn- old-lane
  "A lane as the pre-4270c23 `make-lane` built it: no :occupants."
  [cfg]
  {:cfg       cfg
   :semaphore (Semaphore. (int (:permits cfg)) true)
   :waiting   (atom 0)
   :stats     (atom {:admitted 0 :rejected-full 0 :rejected-wait 0 :timed-out 0})})

(defn- seed-old-lanes!
  "Every lane of the old shape; returns the seeded map."
  []
  (reset! @lanes-var
          (into {} (map (fn [[k cfg]] [k (old-lane cfg)])) adm/default-lanes)))

(use-fixtures :each
  (fn [t]
    (try (t) (finally (adm/configure!)))))

(deftest admit-and-status-survive-lanes-built-by-older-code
  (let [seeded    (seed-old-lanes!)
        ^Semaphore sem (get-in seeded [:heavy :semaphore])
        stats-atom     (get-in seeded [:heavy :stats])]
    (testing "a call admitted before the reload still holds its permit"
      (is (.tryAcquire sem)))
    (let [a (adm/admit! :heavy {:command "structural-grep" :scope "p"})]
      (testing "admit! over an old-shape lane admits and tracks the occupant"
        (is (fn? (:release a)))
        (is (nil? (:rejected a))))
      (let [heavy (get (adm/snapshot) :heavy)]
        (testing "the migrated lane kept its semaphore, counters and permits"
          (is (identical? sem (get-in @@lanes-var [:heavy :semaphore])))
          (is (identical? stats-atom (get-in @@lanes-var [:heavy :stats])))
          (is (= 2 (:running heavy)) "the pre-reload permit plus the new one")
          (is (= 1 (:admitted heavy))))
        (testing "the new call is listed as an occupant"
          (is (= ["structural-grep"] (mapv :command (:occupants heavy))))))
      (testing "lanes-view answers over the migrated holder"
        (is (= 2 (get-in (adm/lanes-view) [:heavy :running]))))
      ((:release a))
      (testing "the pre-reload call releases into the same semaphore"
        (.release sem)
        (is (= 0 (get-in (adm/snapshot) [:heavy :running])))
        (is (empty? (get-in (adm/snapshot) [:heavy :occupants])))))))

(deftest record-timeout-over-an-old-lane-does-not-throw
  (seed-old-lanes!)
  (is (nil? (adm/record-timeout! :edit "no-such-occupant")))
  (is (= 1 (get-in (adm/snapshot) [:edit :timed-out]))))

(deftest revalidate-migrates-in-place-and-is-idempotent
  (testing "no lanes built: nothing is built"
    (reset! @lanes-var nil)
    (is (nil? (adm/revalidate!)))
    (is (nil? @@lanes-var)))
  (testing "old lanes gain :occupants and keep every existing value"
    (let [seeded (seed-old-lanes!)
          after  (adm/revalidate!)]
      (doseq [k (keys adm/default-lanes)]
        (is (some? (get-in after [k :occupants])) (str k))
        (doseq [kk [:cfg :semaphore :waiting :stats]]
          (is (identical? (get-in seeded [k kk]) (get-in after [k kk])) (str k " " kk))))
      (testing "a second pass leaves the holder untouched"
        (is (identical? after (adm/revalidate!))))))
  (testing "a nil-valued key is refilled too"
    (swap! @lanes-var assoc-in [:read :occupants] nil)
    (is (map? @(get-in (adm/revalidate!) [:read :occupants])))))

(deftest the-mount-revalidates-admission-first
  (is (= [:carto-admission-revalidate 'hive-carto.cartography.admission/revalidate!]
         (first @#'carto-init/post-init-hooks)))
  (is (some? (requiring-resolve 'hive-carto.cartography.admission/revalidate!))))

(deftest render-parser-drops-an-instance-of-a-dead-protocol-generation
  (let [active @#'parser/active
        before @active]
    (try
      (reset! active (reify Object))
      (is (identical? parser/default-parser (parser/current-parser)))
      (is (satisfies? render-p/ICartoParser @active) "the holder is repaired")
      (is (vector? (parser/parse-render {})))
      (finally (reset! active before)))))

(deftest cljel-source-drops-an-instance-of-a-dead-protocol-generation
  (let [active @#'cljel-addon/active
        before @active]
    (try
      (reset! active (reify Object))
      (is (satisfies? scan-ports/ICljelAnalysisSource (cljel-addon/current-source)))
      (is (nil? @active) "the holder is repaired")
      (finally (reset! active before)))))
