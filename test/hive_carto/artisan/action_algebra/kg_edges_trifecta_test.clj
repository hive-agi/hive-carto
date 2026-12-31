;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.kg-edges-trifecta-test
  "Trifecta contract for Undo-history v2 Phase 3 commit-DAG KG-edge projection
.

   Subject: `kg-edges/commit-edges` — pure projection of a commit into advisory
   :kg-edge rows (:commit/follows parent + :commit/touches-qn per touched qn,
   deterministic ids). Plus an integration deftest exercising the advisory write
   (`project-commit-edges!`) against an isolated datascript slot.

   Facets:
   - golden:   stable edge rows across root/child/no-qns/dedup shapes
   - property: subject is total and emits only well-formed commit-edge rows
   - mutation: a dropped :commit/follows edge and a wrong :kg-edge/from are caught"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.action-algebra.kg-edges :as kge]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]
            [hive-carto.runtime.ports :as ports]))

;; =============================================================================
;; Cases — commit shapes (subject dispatches on {:m :scope})
;; =============================================================================

(def ^:private cases
  {:root      {:m {:id "c1" :parent-id nil :qns ["a/f" "a/g"]} :scope "s"}
   :child     {:m {:id "c2" :parent-id "c1" :qns ["a/f"]}      :scope "s"}
   :no-qns    {:m {:id "c3" :parent-id "c1" :qns []}           :scope "s"}
   :empty-root {:m {:id "c4" :parent-id "" :qns []}            :scope "s"}
   :dedup-qns {:m {:id "c5" :parent-id nil :qns ["a/f" "a/f" nil ""]} :scope "s"}})

(defn run-commit-edges
  "Dispatch a case {:m :scope} through the pure projection."
  [{:keys [m scope]}]
  (kge/commit-edges m scope))

;; =============================================================================
;; Generator — random commits prove totality + well-formedness
;; =============================================================================

(def ^:private gen-case
  (gen/fmap
   (fn [[idn pn qns]]
     {:m {:id        (str "c" idn)
          :parent-id (when (odd? idn) (str "p" pn))
          :qns       qns}
      :scope "s"})
   (gen/tuple gen/nat gen/nat
              (gen/vector (gen/elements ["a/f" "a/g" "b/h"]) 0 4))))

(defn- edges-shape-ok?
  "Property predicate (receives OUTPUT): a vec of well-formed commit-edge rows."
  [out]
  (and (vector? out)
       (every? (fn [e]
                 (and (map? e)
                      (string? (:kg-edge/id e))
                      (str/starts-with? (:kg-edge/id e) "commit-edge:")
                      (contains? #{:commit/follows :commit/touches-qn}
                                 (:kg-edge/relation e))
                      (string? (:kg-edge/from e))
                      (string? (:kg-edge/to e))
                      (= "s" (:kg-edge/scope e))))
               out)))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta commit-edges-contract
  hive-carto.artisan.action-algebra.kg-edges-trifecta-test/run-commit-edges
  {:golden-path   "test/golden/action-algebra/commit-edges.edn"
   :cases         cases
   :gen           gen-case
   :pred          edges-shape-ok?
   :property-type :pred
   :num-tests     100
   :mutations
   [["drop-follows"
     (fn [{:keys [m scope]}]
       (filterv #(not= :commit/follows (:kg-edge/relation %))
                (kge/commit-edges m scope)))]
    ["wrong-from"
     (fn [{:keys [m scope]}]
       (mapv #(assoc % :kg-edge/from "WRONG") (kge/commit-edges m scope)))]]})

;; =============================================================================
;; Integration — the advisory write against an isolated datascript slot
;; =============================================================================

(deftest project-commit-edges-writes-into-slot
  (testing "edges land in the chosen slot; re-projection keeps the distinct set"
    ;; Runs against an in-memory store installed through runtime.ports. It used
    ;; to `requiring-resolve` hive-mcp's datascript store, so on a cold
    ;; classpath it ERRORED with FileNotFoundException before asserting
    ;; anything — a test that never ran anywhere but a developer's machine.
    (let [store  (mem-slot/create!)
          commit {:commit/id "c2" :commit/parent-id "c1"}]
      (try
        (ports/with-ports (mem-slot/port-map store)
          (kge/project-commit-edges! commit ["a/f" "a/g"] "test-scope" :aa-edge-test)
          ;; re-project: deterministic ids upsert, the distinct relation set is stable
          (kge/project-commit-edges! commit ["a/f" "a/g"] "test-scope" :aa-edge-test)
          (let [pairs (set (slots/query :aa-edge-test
                                        '[:find ?rel ?to
                                          :where
                                          [?e :kg-edge/relation ?rel]
                                          [?e :kg-edge/to ?to]]))]
            (is (= #{[:commit/follows "c1"]
                     [:commit/touches-qn "a/f"]
                     [:commit/touches-qn "a/g"]}
                   pairs)
                "1 follows + 2 touches projected; re-projection adds no new pairs")))
        (finally (mem-slot/destroy! store))))))

(deftest project-commit-edges-no-op-without-slot
  (testing "no scope or no slot -> nil, never throws"
    (is (nil? (kge/project-commit-edges! {:commit/id "c1"} ["a/f"] nil :default)))
    (is (nil? (kge/project-commit-edges! {:commit/id "c1"} ["a/f"] "s" nil)))))
