;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.occurrence-edges-test
  "Occurrence-level call edges: collector, deterministic identity, schema/pull
   publication, and caller-row projection."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.edge-helpers :as helpers]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.repository.registry :as registry]
            [hive-carto.cartography.repository.schema-adapter :as schema]
            [hive-carto.cartography.scan.edge :as edge]))

(def ^:private name->id
  {"sample.caller/run" "caller-id"
   "sample.target/parse" "target-id"})

(def ^:private coordinate-calls
  [{:caller-ns 'sample.caller :caller-fn 'run
    :callee-ns 'sample.target :callee-fn 'parse
    :file "/fixture/src/sample/caller.clj" :line 10 :col 5}
   {:caller-ns 'sample.caller :caller-fn 'run
    :callee-ns 'sample.target :callee-fn 'parse
    :file "/fixture/src/sample/caller.clj" :line 12 :col 7}])

(deftest collector-keeps-each-call-site
  (let [edges (edge/collect-call-edges coordinate-calls name->id)]
    (is (= [{:file "/fixture/src/sample/caller.clj" :line 10 :col 5}
            {:file "/fixture/src/sample/caller.clj" :line 12 :col 7}]
           (mapv #(select-keys % [:file :line :col]) edges)))
    (is (every? #(= [:depends-on :automated 0.95]
                    [(:relation %) (:source-type %) (:confidence %)])
                edges))))

(deftest lsp-row-and-workspace-uri-normalize-before-promotion
  (let [calls [{:caller-ns 'sample.caller :caller-fn 'run
                :callee-ns 'sample.target :callee-fn 'parse
                :file "file:///workspace/fixture/src/sample/caller.clj"
                :row 10 :column 5}]
        normalized (edge/normalize-call-graph
                    calls
                    #(subs % (count "/workspace")))
        promoted (edge/collect-call-edges normalized name->id)]
    (is (= [{:file "/fixture/src/sample/caller.clj" :line 10 :col 5}]
           (mapv #(select-keys % [:file :line :col]) promoted)))
    (is (= 10 (:row (first normalized)))
        "raw LSP provenance remains available for diagnostics.")))

(deftest incremental-promotion-is-restricted-to-selected-source-files
  (let [selected "/fixture/src/selected.clj"
        other    "/fixture/src/other.clj"
        calls    [{:caller-ns 'sample.caller :caller-fn 'selected
                   :callee-ns 'sample.target :callee-fn 'parse
                   :file selected :line 10}
                  {:caller-ns 'sample.caller :caller-fn 'other
                   :callee-ns 'sample.target :callee-fn 'parse
                   :file other :line 20}
                  ;; No physical owner: only a full scan may decide its fate.
                  {:caller-ns 'sample.caller :caller-fn 'unknown
                   :callee-ns 'sample.target :callee-fn 'parse}]]
    (is (= [selected]
           (mapv :file (edge/retain-call-graph-files calls [selected])))
        "An incremental scan never writes aggregate edges for unselected files.")))

(deftest kondo-enrichment-turns-lsp-aggregates-into-exact-occurrences
  (let [lsp [{:caller-ns 'sample.caller :caller-fn 'run
              :callee-ns 'sample.target :callee-fn 'parse
              :file "/fixture/src/sample/caller.clj" :line 10 :row 10}
             ;; Sidecar may repeat its aggregate record. Kondo positions must
             ;; be emitted once each, never multiplied by this duplicate.
             {:caller-ns 'sample.caller :caller-fn 'run
              :callee-ns 'sample.target :callee-fn 'parse
              :file "/fixture/src/sample/caller.clj" :line 10 :row 10}
             ;; No analyzer match: retain aggregate fact, do not invent a col.
             {:caller-ns 'sample.caller :caller-fn 'run
              :callee-ns 'sample.target :callee-fn 'other
              :file "/fixture/src/sample/caller.clj" :line 12 :row 12}]
        usages [{:from 'sample.caller :from-var 'run
                 :to 'sample.target :name 'parse
                 :filename "/fixture/src/sample/caller.clj" :row 10 :col 5}
                {:from 'sample.caller :from-var 'run
                 :to 'sample.target :name 'parse
                 :filename "/fixture/src/sample/caller.clj" :row 10 :col 23}]
        enriched (edge/enrich-call-graph-locations lsp usages)]
    (is (= [[10 5] [10 23] [12 nil]]
           (mapv (juxt :line :col) enriched)))
    (is (= [10 10 12] (mapv :row enriched))
        "Raw LSP rows survive enrichment for diagnostics.")
    (is (= 2 (count (filter edge/complete-occurrence? enriched))))))

(deftest aggregate-migration-never-drops-a-current-unlocated-twin
  (let [scope "fixture"
        exact {:from "caller-id" :to "target-id" :relation :depends-on
               :source-type :automated :file "/fixture/a.clj" :line 10 :col 5}
        unlocated {:from "caller-id" :to "target-id" :relation :depends-on
                   :source-type :automated :file "/fixture/a.clj" :line 12}
        old-id (cid/canonical-edge-id "caller-id" "target-id" :depends-on
                                      scope :automated)]
    (testing "all current siblings exact => legacy aggregate is superseded"
      (is (= [old-id] (edge/superseded-aggregate-edge-ids scope [exact]))))
    (testing "one current unlocated sibling => aggregate remains as its fact"
      (is (= [] (edge/superseded-aggregate-edge-ids scope [exact unlocated]))))))

(deftest located-aggregate-migration-survives-a-replaced-caller-node-id
  (let [exact {:from "fresh-caller-id" :to "target-id" :relation :depends-on
               :source-type :automated :file "/fixture/a.clj" :line 10 :col 5}
        old-partial {:from "old-duplicate-id" :to "target-id" :relation :depends-on
                     :source-type :automated :file "/fixture/a.clj" :line 10}]
    (testing "source-line selector deliberately does not rely on the stale node id"
      (is (= [{:to "target-id" :relation :depends-on :source-type :automated
               :file "/fixture/a.clj" :line 10}]
             (edge/superseded-located-aggregate-selectors [exact]))))
    (testing "a current no-column fact on the same line blocks migration"
      (is (= [] (edge/superseded-located-aggregate-selectors
                 [exact old-partial]))))))

(deftest occurrence-identity-is-distinct-and-legacy-stays-frozen
  (let [now       (java.util.Date. 0)
        collected (edge/collect-call-edges coordinate-calls name->id)
        txs       (mapv #(edge/->kg-edge-tx now "fixture" %) collected)
        legacy    (edge/->kg-edge-tx now "fixture"
                                     {:from "caller-id" :to "target-id"
                                      :relation :depends-on :source-type :automated})]
    (is (= 2 (count (set (map :kg-edge/id txs)))))
    (is (= (cid/canonical-edge-id "caller-id" "target-id" :depends-on
                                  "fixture" :automated)
           (:kg-edge/id legacy))
        "No coordinates preserves existing edge identity.")
    (is (not (contains? legacy :kg-edge/file)))
    (is (= #{["/fixture/src/sample/caller.clj" 10 5]
             ["/fixture/src/sample/caller.clj" 12 7]}
           (set (map (juxt :kg-edge/file :kg-edge/line :kg-edge/col) txs))))))

(deftest schema-and-pulls-publish-occurrence-fields
  (testing "all storage adapters receive typed coordinate attrs"
    (is (= :db.type/string (get-in schema/attr-spec [:kg-edge/file :type])))
    (is (= :db.type/long (get-in schema/attr-spec [:kg-edge/line :type])))
    (is (= :db.type/long (get-in schema/attr-spec [:kg-edge/col :type]))))
  (testing "repository query pull keeps coordinate metadata"
    (let [pull (nth (nth (:datalog (registry/build-spec
                                    :callers
                                    {:node "target-id" :rel :depends-on
                                     :scopes ["fixture"]}))
                         1)
                    2)]
      (is (every? (set pull) [:kg-edge/file :kg-edge/line :kg-edge/col]))))
  (testing "carto callers' direct KG pull keeps coordinate metadata"
    (let [seen (atom nil)]
      (with-redefs [helpers/carto-slot-query (fn [q _] (reset! seen q) [])
                    resolve/resolve-scope (constantly {:scopes []})]
        (helpers/carto-edges-grouped :kg-edge/to ["target-id"] nil))
      (let [pull (nth (nth @seen 2) 2)]
        (is (every? (set pull) [:kg-edge/file :kg-edge/line :kg-edge/col
                                 :kg-edge/source-type]))))))

(deftest caller-row-prefers-occurrence-over-definition-location
  (let [rows (helpers/select-neighbors
              [{:kg-edge/from "caller-id" :kg-edge/to "target-id"
                :kg-edge/relation :depends-on :kg-edge/confidence 0.95
                :kg-edge/file "/fixture/src/sample/caller.clj"
                :kg-edge/line 12 :kg-edge/col 7}]
              {:relation :depends-on
               :neighbor-key :kg-edge/from
               :id-set #{"target-id"}
               :edge->row-fn (fn [id confidence]
                               {:qn "sample.caller/run" :id id
                                :file "/fixture/src/sample/caller.clj"
                                :line 3 :confidence confidence})})]
    (is (= [{:qn "sample.caller/run" :id "caller-id"
             :file "/fixture/src/sample/caller.clj" :line 12 :col 7
             :definition-file "/fixture/src/sample/caller.clj"
             :definition-line 3 :confidence 0.95}]
           rows))))
