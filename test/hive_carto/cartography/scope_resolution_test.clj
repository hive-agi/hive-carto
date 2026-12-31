;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-resolution-test
  "Regression lock for the read-path scope silent-zero
.

   The :carto KG stores :kg-edge/scope (and snippet project-id) under
   heterogeneous values — a bare project-id, an absolute path, or an alias.
   Before the fix, the MCP read handlers (carto_search / carto_callers /
   carto_definition) filtered by the RAW scope, so a path-form scope silently
   returned 0 / a truncated set while the project-id form returned the real
   hits. The fix canonicalizes scope to its project-id and queries the full
   alias-set bucket at the resolution + edge + search chokepoints
   (artisan.carto.read.resolve/{canonical-pid,resolve-scope}).

   Invariant locked here: a path-form scope and its project-id form must
   resolve + bucket identically, so every read returns the SAME result
   regardless of scope form.

   Tagged ^:integration — exercises the live :carto slot + .hive-project.edn
   walk-up (mirrors locator_contract_test's live-FS discipline). Nothing
   excludes :integration from any runner, so these RUN in CI: the sibling
   repos are therefore DERIVED (test-support.repos) and presence-gated, never
   named as /home/<user> literals."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.test-support.repos :as repos]
            [hive-carto.carto-editing.queries :as cq]))

(def ^:private pid "hive-knowledge")

(deftest ^:integration resolve-scope-path-eq-pid
  ;; canonical-pid walks .hive-project.edn ON DISK. With the repo absent it
  ;; returns the path VERBATIM rather than the short pid, so these assertions
  ;; are about a real tree being present and must be gated on one.
  (repos/when-sibling
   "resolve-scope-path-eq-pid" pid
   (fn [path]
     (testing "canonical-pid maps a path to its project-id and is idempotent on a pid"
       (is (= pid (resolve/canonical-pid path)))
       (is (= pid (resolve/canonical-pid pid))))
     (testing "resolve-scope yields identical :pid + alias-set bucket for path and project-id"
       (let [a (resolve/resolve-scope path)
             b (resolve/resolve-scope pid)]
         (is (= (:pid a) (:pid b)) "same canonical pid")
         (is (= (set (:scopes a)) (set (:scopes b))) "same alias-set bucket")
         (is (contains? (set (:scopes a)) pid) "bucket always contains the project-id"))))))

(deftest resolve-scope-blank-is-cross-project
  ;; Pure — no disk, no host. Split out of the gated test above so that the
  ;; total-function half keeps running on every host, including a clean CI box.
  (testing "nil/blank scope -> no filter (cross-project)"
    (is (= {:pid nil :scopes nil} (resolve/resolve-scope nil)))
    (is (= {:pid nil :scopes nil} (resolve/resolve-scope "   ")))))

(defn- read-counts
  "Result-shape counts for the three scope-sensitive read tools."
  [qn ns-pattern scope]
  {:callers (count (cq/carto-callers {:qn qn :scope scope}))
   :def-cc  (-> (cq/carto-definition {:qn qn :scope scope}) first :caller-count)
   :search  (count (cq/carto-search {:ns-pattern ns-pattern :scope scope :limit 50}))})

(deftest ^:integration read-path-scope-invariant
  (repos/when-sibling
   "read-path-scope-invariant" pid
   (fn [path]
     (testing "single-snippet qn: by-path == by-project-id"
       (let [by-pid (read-counts "hive-carto.cartography.scope/canonical"
                                 "hive-carto.cartography.scope" pid)]
         ;; Both sides are 0 when nothing is scanned, and 0 = 0 would pass
         ;; while comparing nothing. Assert only on a reading with substance.
         (when (repos/skip-if-vacuous "read-path-scope-invariant" by-pid)
           (is (= by-pid
                  (read-counts "hive-carto.cartography.scope/canonical"
                               "hive-carto.cartography.scope" path))))))))
  (repos/when-sibling
   "read-path-scope-invariant/duplicate-qn" "hive-mcp"
   (fn [mcp-path]
     (testing "duplicate-snippet qn (the resolution-gap case): by-path == by-project-id"
       (let [by-pid (read-counts "hive-mcp.knowledge-graph.slots/transact!"
                                 "hive-mcp.knowledge-graph.slots" "hive-mcp")]
         (when (repos/skip-if-vacuous "read-path-scope-invariant/duplicate-qn" by-pid)
           (is (= by-pid
                  (read-counts "hive-mcp.knowledge-graph.slots/transact!"
                               "hive-mcp.knowledge-graph.slots" mcp-path)))))))))

(deftest ^:integration batch-call-edges-scope-invariant
  (repos/when-sibling
   "batch-call-edges-scope-invariant" "hive-mcp"
   (fn [mcp-path]
     (testing "batch-call-edges-by-qn (powers keystone/purity-taint detectors +
               multi-search kg-rank) returns identical caller-counts by-path and
               by-project-id — the completeness-audit chokepoint"
       (let [qns    ["hive-mcp.knowledge-graph.slots/transact!"
                     "hive-mcp.knowledge-graph.slots/query"]
             by-pid (:qn->caller-cnt (cq/batch-call-edges-by-qn {:qns qns :scope "hive-mcp"}))]
         (when (repos/skip-if-vacuous "batch-call-edges-scope-invariant" by-pid)
           (is (= by-pid
                  (:qn->caller-cnt (cq/batch-call-edges-by-qn
                                    {:qns qns :scope mcp-path}))))))))))

(comment
  (clojure.test/run-tests 'hive-carto.cartography.scope-resolution-test))
