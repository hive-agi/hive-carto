;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.edges-grouped-node-first-test
  "The edges of a node are looked up by node. The scope only filters what the
   node lookup returned: a scope clause in the query lets the store read every
   edge of the scope to answer for one function."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-test.isolation :as iso]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.test-support.carto-isolation :as cis]))

(use-fixtures :each (iso/with-isolations :carto))

(def ^:private aliases
  "Every stored spelling of the scope of proj-x."
  {"proj-x"      ["proj-x" "/work/proj-x"]
   "/work/proj-x" ["proj-x" "/work/proj-x"]
   "proj-y"      ["proj-y"]
   "proj-empty"  ["proj-empty"]})

(defn- seed! []
  (cis/seed-edges!
   [(cis/edge "e1" "a/foo" "b/bar" :depends-on "proj-x")
    (cis/edge "e2" "a/foo" "c/baz" :depends-on "/work/proj-x")
    (cis/edge "e3" "a/foo" "b/bar" :implements "proj-y")
    (cis/edge "e4" "x/p" "b/bar" :depends-on "proj-y")
    (cis/edge "e5" "x/p" "y/q" :depends-on "proj-x")]))

(defn- lookup
  "[{node #{[from to scope]}} queries] of one grouped lookup."
  [dir ids scope]
  (let [queries (atom [])
        ask     edges/carto-slot-query]
    (with-redefs [resolve/resolve-scope  (fn [s] {:pid s :scopes (get aliases s)})
                  edges/carto-slot-query (fn [q inputs]
                                           (swap! queries conj q)
                                           (ask q inputs))]
      [(update-vals (edges/carto-edges-grouped dir ids scope)
                    #(set (map (juxt :kg-edge/from :kg-edge/to :kg-edge/scope) %)))
       @queries])))

(deftest a-scope-keeps-its-own-edges-in-every-spelling
  (seed!)
  (doseq [scope ["proj-x" "/work/proj-x"]]
    (testing scope
      (is (= {"a/foo" #{["a/foo" "b/bar" "proj-x"] ["a/foo" "c/baz" "/work/proj-x"]}
              "x/p"   #{["x/p" "y/q" "proj-x"]}}
             (first (lookup :kg-edge/from ["a/foo" "x/p"] scope))))
      (is (= {"b/bar" #{["a/foo" "b/bar" "proj-x"]}}
             (first (lookup :kg-edge/to ["b/bar"] scope)))))))

(deftest no-scope-keeps-every-edge
  (seed!)
  (is (= {"b/bar" #{["a/foo" "b/bar" "proj-x"]
                    ["a/foo" "b/bar" "proj-y"]
                    ["x/p" "b/bar" "proj-y"]}}
         (first (lookup :kg-edge/to ["b/bar"] nil)))))

(deftest a-node-with-edges-in-other-scopes-only-has-no-key
  (seed!)
  (is (= {} (first (lookup :kg-edge/to ["b/bar"] "proj-empty")))))

(deftest the-store-is-never-asked-by-scope
  (seed!)
  (doseq [dir   [:kg-edge/from :kg-edge/to]
          scope ["proj-x" nil]]
    (testing [dir scope]
      (let [[_ queries] (lookup dir ["a/foo" "b/bar"] scope)
            clauses     (fn [q] (rest (drop-while #(not= :where %) q)))]
        (is (= [[['?e dir '?n]]] (mapv (comp vec clauses) queries)))))))
