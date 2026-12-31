(ns hive-carto.cartography.handlers.datalog-test
  "Covers the absent-attribute diagnostic on the read-only Datalog runner:
   a zero-result query naming an attribute not present in the target slot
   gets a loud :warnings entry instead of a silent []. Hermetic — kg-q is
   stubbed, no live slot is touched."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.datalog :as sut]))

(defn- stub-kg-q
  "A bound-slot query fn double: ignores the query, returns `attrs` as datom
   rows ([attr] tuples) so absent-attr-warning's `(map first)` recovers the
   present-attribute set."
  [attrs]
  (fn [_q & _ins] (map vector attrs)))

(deftest referenced-attrs-takes-attribute-position-only
  (testing "keywords in attribute position (2nd datom slot) are collected"
    (is (= #{:kg-edge/from :kg-edge/relation}
           (#'sut/referenced-attrs
            '[:find ?f :where [?e :kg-edge/from ?f] [?e :kg-edge/relation ?r]]))))
  (testing "value-position keywords and predicate clauses are ignored"
    (is (= #{:kg-edge/relation}
           (#'sut/referenced-attrs
            '[:find ?e :where [?e :kg-edge/relation :implements] [(pos? ?e)]])))))

(deftest absent-attr-warning-behaviour
  (let [present [:kg-edge/from :kg-edge/relation :disc/path]
        kg-q    (stub-kg-q present)]
    (testing "an absent attribute yields a warning naming it"
      (let [w (#'sut/absent-attr-warning
               '[:find ?n :where [?e :carto/namespace ?n]] kg-q :carto)]
        (is (string? w))
        (is (re-find #":carto/namespace" w))
        (is (re-find #"absent" w))))
    (testing ":carto slot warning carries the form-level redirect hint"
      (let [w (#'sut/absent-attr-warning
               '[:find ?n :where [?e :carto/namespace ?n]] kg-q :carto)]
        (is (re-find #"search/definition/callers" w))
        (is (re-find #"form/snippet entities" w))))
    (testing "all-present attributes produce no warning"
      (is (nil? (#'sut/absent-attr-warning
                 '[:find ?f :where [?e :kg-edge/from ?f]] kg-q :carto))))
    (testing "a non-:carto slot omits the carto-specific hint"
      (let [w (#'sut/absent-attr-warning
               '[:find ?x :where [?e :bogus/attr ?x]] kg-q :default)]
        (is (string? w))
        (is (not (re-find #"form/snippet entities" w)))))
    (testing "an empty present-set (slot unavailable) yields no false warning"
      (is (nil? (#'sut/absent-attr-warning
                 '[:find ?n :where [?e :carto/namespace ?n]] (stub-kg-q []) :carto))))))
