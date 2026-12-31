;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query.datalog-test
  "Map-first carto datalog over an ISOLATED in-memory code-graph.

   Demonstrates the write+query harness: the :carto isolation fixture gives
   a fresh in-memory KG slot, `seed-edges!` writes a synthetic graph, and
   `query-carto-datalog` reads it back — no disk scan, no prod mutation."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.data.json :as json]
            [hive-test.isolation :as iso]
            [hive-carto.cartography.test-support.carto-isolation :as cis]
            [hive-carto.cartography.query.datalog :as cq]
            [hive-carto.cartography.handlers.datalog-carto :as dc]))

(use-fixtures :each (iso/with-isolations :carto))

(deftest carto-datalog-over-isolated-graph
  (testing "seeded edges are queryable via carto datalog; prod is untouched"
    (cis/seed-edges!
     [(cis/edge "e1" "a/foo" "b/bar" :depends-on)
      (cis/edge "e2" "a/foo" "c/baz" :depends-on)
      (cis/edge "e3" "x/p" "y/q" :implements)])
    (let [r (cq/query-carto-datalog
             {:datalog "[:find ?rel (count ?e) :where [?e :kg-edge/relation ?rel]]"})]
      (is (:success r))
      (is (= :carto (:slot r)))
      (is (= #{[:depends-on 2] [:implements 1]} (set (:results r)))))))

(deftest callees-of-a-form
  (testing "datalog answers a real code-graph question (callees of a/foo)"
    (cis/seed-edges!
     [(cis/edge "e1" "a/foo" "b/bar" :depends-on)
      (cis/edge "e2" "a/foo" "c/baz" :depends-on)])
    (let [r (cq/query-carto-datalog
             {:datalog "[:find ?to :where [?e :kg-edge/from \"a/foo\"] [?e :kg-edge/to ?to]]"})]
      (is (:success r))
      (is (= #{"b/bar" "c/baz"} (set (map first (:results r))))))))

(deftest read-only-gate-rejects-mutations
  (testing "the shared read-only gate blocks mutating syntax on the carto slot"
    (let [r (cq/query-carto-datalog {:datalog "[:find ?e :where [:db/add ?e]]"})]
      (is (not (:success r)))
      (is (re-find #"mutating syntax" (:error r))))))

(deftest isolation-is-fresh-per-test
  (testing "each test gets an empty graph — no leak from prior deftests"
    (let [r (cq/query-carto-datalog
             {:datalog "[:find (count ?e) . :where [?e :kg-edge/id]]"})]
      (is (:success r))
      ;; scalar find over an empty store yields nil (no rows)
      (is (contains? #{nil 0} (:results r))))))

(deftest rejects-arbitrary-fn-calls
  (testing "datalog-parser allowlist blocks code execution via :where fn calls"
    (doseq [bad ["[:find ?e :where [?e :kg-edge/id ?i] [(slurp \"/etc/passwd\") ?e]]"
                 "[:find ?e :where [?e :kg-edge/id ?i] [(clojure.java.shell/sh \"id\") ?e]]"
                 "[:find ?e :where [?e :kg-edge/id ?i] [(System/exit 0)]]"]]
      (let [r (cq/query-carto-datalog {:datalog bad})]
        (is (not (:success r)) (str "must reject: " bad))
        (is (re-find #"non-allowlisted" (:error r)))))))

(deftest rejects-malformed-query
  (testing "datalog.parser rejects structurally invalid queries up front"
    (let [r (cq/query-carto-datalog {:datalog "[:find :where]"})]
      (is (not (:success r)))
      (is (re-find #"invalid datalog" (:error r))))))

;; =============================================================================
;; MCP emit boundary: keyword namespaces survive JSON serialization
;; =============================================================================

(deftest handler-json-preserves-relation-value-keyword
  (testing "carto datalog MCP handler renders a relation VALUE with its colon"
    (cis/seed-edges! [(cis/edge "e1" "a/foo" "b/bar" :depends-on)])
    (let [resp (dc/handle-carto-datalog
                {:datalog "[:find ?rel :where [?e :kg-edge/relation ?rel]]"})
          data (json/read-str (:text resp))]
      ;; faithful render: :depends-on -> ":depends-on", NOT "depends-on"
      (is (= [[":depends-on"]] (get data "results"))))))

(deftest handler-json-preserves-attribute-namespace
  (testing "binding ?a to attributes keeps the full :kg-edge/* namespace in JSON"
    (cis/seed-edges! [(cis/edge "e1" "a/foo" "b/bar" :depends-on)
                      (cis/edge "e2" "x/p" "y/q" :implements)])
    (let [resp (dc/handle-carto-datalog
                {:datalog "[:find ?a :where [?e :kg-edge/relation _] [?e ?a _]]"})
          data (json/read-str (:text resp))
          attrs (set (flatten (get data "results")))]
      ;; the schema-discovery query the bug made useless: namespaces intact,
      ;; no collapse of :kg-edge/relation -> "relation"
      (is (contains? attrs ":kg-edge/relation") (str "got: " attrs))
      (is (contains? attrs ":kg-edge/from"))
      (is (not (contains? attrs "relation"))
          "namespace must NOT be stripped"))))

(deftest allows-safe-builtins
  (testing "comparison + clojure.string predicates are permitted in :where"
    (cis/seed-edges! [(cis/edge "e1" "a/carto-fn" "b/bar" :depends-on)
                      (cis/edge "e2" "z/other" "c/baz" :depends-on)])
    (let [r (cq/query-carto-datalog
             {:datalog "[:find ?from :where [?e :kg-edge/from ?from] [(clojure.string/includes? ?from \"carto\")]]"})]
      (is (:success r))
      (is (= #{"a/carto-fn"} (set (map first (:results r))))))))

(deftest scope-filters-carto-edges
  (testing ":scope narrows carto datalog to in-scope :kg-edge entities"
    (cis/seed-edges!
     [(cis/edge "e1" "a/foo" "b/bar" :depends-on "proj-x")
      (cis/edge "e2" "a/foo" "c/baz" :depends-on "proj-x")
      (cis/edge "e3" "x/p" "y/q" :implements "proj-y")])
    (let [all    (cq/query-carto-datalog {:datalog "[:find ?e :where [?e :kg-edge/relation _]]"})
          scoped (cq/query-carto-datalog {:datalog "[:find ?e :where [?e :kg-edge/relation _]]"
                                          :scope   "proj-x"})]
      (is (= 3 (:result-count all)))
      (is (= 2 (:result-count scoped)) "scope must filter to proj-x's 2 edges")
      (is (= "proj-x" (:scope scoped))))))

(deftest scope-warns-when-inapplicable
  (testing ":scope passed but no scopeable entity var -> loud warning, unscoped"
    (cis/seed-edges! [(cis/edge "e1" "a/foo" "b/bar" :depends-on "proj-x")
                      (cis/edge "e2" "x/p" "y/q" :implements "proj-y")])
    (let [r (cq/query-carto-datalog
             {:datalog "[:find ?rel :where [_ :kg-edge/relation ?rel]]"
              :scope   "proj-x"})]
      (is (:success r))
      (is (= "proj-x" (:scope r)))
      (is (seq (:warnings r)) "must warn that scope was not applied"))))

(deftest handler-threads-scope
  (testing "MCP handler forwards :scope so carto datalog is scope-filtered"
    (cis/seed-edges!
     [(cis/edge "e1" "a/foo" "b/bar" :depends-on "proj-x")
      (cis/edge "e2" "x/p" "y/q" :implements "proj-y")])
    (let [resp (dc/handle-carto-datalog
                {:datalog "[:find ?e :where [?e :kg-edge/relation _]]" :scope "proj-x"})
          data (json/read-str (:text resp))]
      (is (= 1 (count (get data "results")))
          "handler must forward scope so only proj-x's single edge remains"))))

(deftest scopeable-vars-and-inject-are-pure
  (testing "scopeable-entity-vars groups entity vars by scope-bearing family"
    (is (= {:kg-edge/scope #{'?e}}
           (cq/scopeable-entity-vars '[:find ?e :where [?e :kg-edge/relation _]])))
    (is (= {:disc/project-id #{'?d}}
           (cq/scopeable-entity-vars '[:find ?p :where [?d :disc/path ?p]])))
    (is (= {:carto.scan-state/project-id #{'?s}}
           (cq/scopeable-entity-vars '[:find ?s :where [?s :carto.scan-state/content _]])))
    (is (empty? (cq/scopeable-entity-vars '[:find ?rel :where [_ :kg-edge/relation ?rel]]))
        "wildcard entity position is not scopeable"))
  (testing "inject-scope appends a scope clause per scopeable var; else no-op"
    (let [r (cq/inject-scope '[:find ?e :where [?e :kg-edge/relation _]] "proj-x")]
      (is (:applied? r))
      (is (= '[:find ?e :where [?e :kg-edge/relation _] [?e :kg-edge/scope "proj-x"]]
             (:query r))))
    (let [r (cq/inject-scope '[:find ?rel :where [_ :kg-edge/relation ?rel]] "proj-x")]
      (is (not (:applied? r)))
      (is (= '[:find ?rel :where [_ :kg-edge/relation ?rel]] (:query r))))))