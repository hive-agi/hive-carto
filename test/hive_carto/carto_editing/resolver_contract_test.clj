;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.resolver-contract-test
  "Contract tests for `ISnippetResolver`.

   Verifies:
   - a stub resolver returns nil on unknown qns,
   - `:entry-ids` carries ALL duplicate rows (not just the first),
   - every non-nil resolution conforms to the `EntryResolution` malli schema,
   - the production `default-resolver` (wrapping private `resolve-qn-raw`)
     produces a valid `EntryResolution` when the vectordb layer is stubbed
     via `with-redefs`, so the test never talks to Milvus.

   Keep this file decoupled from the runtime KG — all external edges are
   stubbed."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [hive-carto.carto-editing.protocols :as cp]
            [hive-carto.carto-editing.queries :as q]))

;; =============================================================================
;; StubResolver — table-driven ISnippetResolver for the pipeline tests
;; =============================================================================

(defn stub-resolver
  "Build a table-driven `ISnippetResolver` from a `{qn -> resolution-map}`
   table. Ignores `scope` — tests that need scope-dependence should supply
   a different fixture per scope."
  [table]
  (reify cp/ISnippetResolver
    (resolve-qn [_ qn _scope]
      (get table qn))))

;; =============================================================================
;; Fixtures — shape mirrors `queries/resolve-qn-raw` output
;; =============================================================================

(def ^:private qn-single "hive-mcp.events.core/dispatch")
(def ^:private qn-dup    "hive-mcp.events.core/handle")
(def ^:private qn-miss   "hive-mcp.nonexistent.ns/not-there")

(def ^:private snippet-single
  {:id    "entry-dispatch-001"
   :tags  ["carto" "ns:hive-mcp.events.core" (str "qn:" qn-single)]
   :content "(defn dispatch [event] ...)"
   :project-id "hive-mcp"})

(def ^:private snippet-dup-a
  {:id    "entry-handle-001"
   :tags  ["carto" "ns:hive-mcp.events.core" (str "qn:" qn-dup)]
   :content "(defn handle [event] ...)"
   :project-id "hive-mcp"})

(def ^:private snippet-dup-b
  {:id    "entry-handle-002"
   :tags  ["carto" "ns:hive-mcp.events.core" (str "qn:" qn-dup)]
   :content "(defn handle [event] ...)"
   :project-id "hive-mcp"})

(def ^:private resolution-single
  {:qn        qn-single
   :entry-id  "entry-dispatch-001"
   :entry-ids ["entry-dispatch-001"]
   :snippet   snippet-single
   :location  {:file "/tmp/fake/src/hive_mcp/events/core.clj"
               :line 42 :col 1
               :form-text "(defn dispatch [event] ...)"}})

(def ^:private resolution-dup
  {:qn        qn-dup
   :entry-id  "entry-handle-001"
   :entry-ids ["entry-handle-001" "entry-handle-002"]
   :snippet   snippet-dup-a
   :location  {:file "/tmp/fake/src/hive_mcp/events/core.clj"
               :line 80 :col 1
               :form-text "(defn handle [event] ...)"}})

(def ^:private table
  {qn-single resolution-single
   qn-dup    resolution-dup})

;; =============================================================================
;; Contract tests
;; =============================================================================

(deftest stub-returns-nil-on-miss
  (testing "resolver returns nil for an unknown qn"
    (let [r (stub-resolver table)]
      (is (nil? (cp/resolve-qn r qn-miss "hive-mcp"))))))

(deftest stub-returns-all-duplicate-entry-ids
  (testing ":entry-ids carries ALL duplicate rows, not just the first"
    (let [r       (stub-resolver table)
          result  (cp/resolve-qn r qn-dup "hive-mcp")]
      (is (= "entry-handle-001" (:entry-id result))
          "singular :entry-id stays at the first row")
      (is (= ["entry-handle-001" "entry-handle-002"] (:entry-ids result))
          ":entry-ids vector carries every duplicate row")
      (is (< 1 (count (:entry-ids result)))
          "fixture proves the duplicate-tolerant path — not just first id"))))

(deftest resolution-conforms-to-malli-schema
  (testing "every non-nil resolution from the stub is schema-valid"
    (let [r (stub-resolver table)]
      (doseq [qn [qn-single qn-dup]]
        (let [resolution (cp/resolve-qn r qn "hive-mcp")]
          (is (some? resolution))
          (is (m/validate cp/EntryResolution resolution)
              (str "resolution for " qn " must conform to EntryResolution: "
                   (pr-str (m/explain cp/EntryResolution resolution))))
          (is (cp/valid-resolution? resolution)))))))

(deftest malli-rejects-missing-entry-ids
  (testing "malli catches resolutions that forget :entry-ids"
    (is (false? (m/validate cp/EntryResolution
                            (dissoc resolution-single :entry-ids))))
    (is (false? (m/validate cp/EntryResolution
                            (assoc resolution-single :entry-ids "not-a-vec"))))))

;; =============================================================================
;; default-resolver — stub query-memory so we never hit Milvus
;; =============================================================================

(defn- query-memory-var
  "Return the `query-memory` Var that the default resolver's read path calls.
   Throws `ExceptionInfo` when the Var no longer exists."
  []
  (or (requiring-resolve 'hive-carto.artisan.carto.read.resolve/query-memory)
      (throw (ex-info "query-memory var not found"
                      {:sym 'hive-carto.artisan.carto.read.resolve/query-memory}))))

(deftest default-resolver-wraps-resolve-qn-raw
  (testing "default-resolver produces a valid EntryResolution for a real qn
            when the underlying query-memory is stubbed"
    (let [qn         "hive-mcp.events.core/dispatch"
          fake-query (fn [_tags _project-id & _opts]
                       [snippet-single])]
      (with-redefs-fn {(query-memory-var) fake-query}
        (fn []
          (let [result (cp/resolve-qn q/default-resolver qn "hive-mcp")]
            (is (some? result) "resolver should hit the stubbed candidate set")
            (is (= qn (:qn result)))
            (is (= "entry-dispatch-001" (:entry-id result)))
            (is (= ["entry-dispatch-001"] (:entry-ids result)))
            (is (m/validate cp/EntryResolution result)
                (str "live default-resolver must yield EntryResolution-valid: "
                     (pr-str (m/explain cp/EntryResolution result))))))))))

(deftest default-resolver-preserves-all-duplicates
  (testing "default-resolver via resolve-qn-raw returns every duplicate id"
    (let [qn         qn-dup
          fake-query (fn [_tags _project-id & _opts]
                       [snippet-dup-a snippet-dup-b])]
      (with-redefs-fn {(query-memory-var) fake-query}
        (fn []
          (let [result (cp/resolve-qn q/default-resolver qn "hive-mcp")]
            (is (some? result))
            (is (= ["entry-handle-001" "entry-handle-002"]
                   (:entry-ids result))
                "live path must preserve duplicate-tolerant :entry-ids semantics")
            (is (m/validate cp/EntryResolution result))))))))
