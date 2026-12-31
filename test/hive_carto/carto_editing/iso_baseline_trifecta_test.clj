;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.iso-baseline-trifecta-test
  "Schema, property and mutation checks for `baseline-gaps`, and the boundary
   `refresh-baseline!` driven through its ports (no KG, no scan)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-carto.carto-editing.iso-baseline :as ib]))

(def ^:private moved "x.moved/f")
(def ^:private kept "a.kept/g")
(def ^:private const "a.kept/k")

(def ^:private cases
  [{:anchors #{moved kept} :resolved #{moved kept} :outgoing {kept 2}}
   {:anchors #{moved kept} :resolved #{kept} :outgoing {kept 1}}
   {:anchors #{kept} :resolved #{kept} :outgoing {kept 3}}
   {:anchors #{const kept} :resolved #{const kept} :outgoing {kept 1 const 0}}
   {:anchors #{} :resolved #{} :outgoing {}}])

(def ^:private Case (into [:enum] cases))

(defn- gaps-law
  "Exactly the anchors with no row, or a row and no outgoing edge; sorted."
  [{:keys [anchors resolved outgoing]} out]
  (= (vec (sort (filter #(or (not (resolved %)) (zero? (get outgoing % 0))) anchors)))
     out))

(hst/deftrifecta-from-schema baseline-gaps-contract
  #'ib/baseline-gaps
  {:in Case
   :out [:vector :string]
   :rel gaps-law
   :contract true
   :num-tests 60
   :seed 0
   :n-cases 5})

(defn- add-edges-everywhere [c] (assoc c :outgoing (zipmap (:anchors c) (repeat 1))
                                       :resolved (:anchors c)))

(defn- no-gap-left? [_ after] (empty? after))

(defprop-metamorphic a-fully-projected-baseline-has-no-gaps
  ib/baseline-gaps
  add-edges-everywhere
  no-gap-left?
  (gen/elements cases)
  {:num-tests 60})

(deftest refresh-rescans-the-pre-write-files-only-when-a-baseline-is-missing
  (testing "a moved anchor with rows but no edges: the files are rescanned"
    (let [rescanned (atom nil)]
      (binding [ib/*edge-census* (fn [anchors _] {:anchors anchors :resolved anchors :outgoing {kept 2}})
                ib/*rescan!*     (fn [files pid] (reset! rescanned [files pid]) {:snippets 3})]
        (let [r (ib/refresh-baseline! {:anchor-qns [moved kept] :files ["/w/x/moved.clj"]
                                       :project-id "acme"})]
          (is (= [moved] (:gaps r)))
          (is (true? (:refreshed? r)))
          (is (= [["/w/x/moved.clj"] "acme"] @rescanned))))))
  (testing "every anchor has a baseline: no rescan"
    (let [rescanned (atom false)]
      (binding [ib/*edge-census* (fn [anchors _] {:anchors anchors :resolved anchors
                                                   :outgoing (zipmap anchors (repeat 1))})
                ib/*rescan!*     (fn [_ _] (reset! rescanned true) {})]
        (is (false? (:refreshed? (ib/refresh-baseline! {:anchor-qns [kept] :files ["/w/a.clj"]
                                                        :project-id "acme"}))))
        (is (false? @rescanned)))))
  (testing "a census that throws never escapes: the edit is not blocked"
    (binding [ib/*edge-census* (fn [_ _] (throw (ex-info "kg down" {})))]
      (let [r (ib/refresh-baseline! {:anchor-qns [kept] :files ["/w/a.clj"] :project-id "acme"})]
        (is (false? (:refreshed? r)))
        (is (= "kg down" (:error r))))))
  (testing "a rescan that reports errors is not a refresh"
    (binding [ib/*edge-census* (fn [anchors _] {:anchors anchors :resolved #{} :outgoing {}})
              ib/*rescan!*     (fn [_ _] {:errors ["boom"]})]
      (is (false? (:refreshed? (ib/refresh-baseline! {:anchor-qns [moved] :files ["/w/x.clj"]
                                                      :project-id "acme"})))))))
