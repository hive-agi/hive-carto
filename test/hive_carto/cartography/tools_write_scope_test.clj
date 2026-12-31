;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.tools-write-scope-test
  "Write commands refuse a cwd-derived scope.

   Containment (carto-editing.patch-scope) stops a write from ESCAPING its
   scope root, but cannot fix a scope that was wrong to begin with: a bare
   write enriches :scope from the MCP server's working directory, so a
   relative path lands inside hive-mcp and is 'contained' there. Dispatch
   therefore refuses write commands that carry no explicit scope, mirroring
   the rule index commands (scan/auto/sync) already follow.

   Covered:
     W1 write command without scope     — refused
     W2 transactional write without one — refused
     W3 write command WITH scope        — dispatches past the scope gate
     W4 read command without scope      — still dispatches (unchanged)
     W5 index command without scope     — still the index refusal (regression)"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.tools :as tools]))

(defn- result-text [r] (str (:text r)))

(defn- write-refusal? [r]
  (boolean (re-find #"refusing to write without an explicit scope"
                    (result-text r))))

(defn- index-refusal? [r]
  (boolean (re-find #"refusing to index without an explicit scope"
                    (result-text r))))

;; =============================================================================
;; W1/W2 — writes refuse a cwd-derived scope
;; =============================================================================

(deftest create-file-without-scope-is-refused
  (testing "a bare create-file never reaches the filesystem"
    (let [r (tools/handle-codebase-map
             {:command "create-file"
              :path "src/stray/should_not_exist.clj"
              :content "(ns stray.should-not-exist)\n"})]
      (is (write-refusal? r))
      (is (re-find #"Pass :scope" (result-text r))
          "the refusal must name the fix"))))

(deftest refactor-tx-without-scope-is-refused
  (testing "transactional writes are gated the same way"
    (let [r (tools/handle-codebase-map
             {:command "refactor-tx"
              :ops [{:op "create-file"
                     :file "src/stray/tx.clj"
                     :content "(ns stray.tx)\n"}]})]
      (is (write-refusal? r)))))

;; =============================================================================
;; W3 — an explicit scope gets past the gate
;; =============================================================================

(deftest write-with-explicit-scope-passes-the-scope-gate
  (testing "supplying :scope clears the dispatch guard"
    (let [r (tools/handle-codebase-map
             {:command "create-file"
              :path "/tmp/carto-tools-scope-probe.clj"
              :content "(ns probe)\n"
              :scope "/home/charlie/PP/hive/hive-carto"})]
      (is (not (write-refusal? r))
          "an explicit scope must not trip the write gate"))))

;; =============================================================================
;; W4/W5 — reads unchanged, index refusal preserved
;; =============================================================================

(deftest read-command-without-scope-still-dispatches
  (testing "read paths keep their cwd enrichment"
    (let [r (tools/handle-codebase-map {:command "carto-editing-status"})]
      (is (not (write-refusal? r)))
      (is (not (index-refusal? r))))))

(deftest index-command-without-scope-still-refuses
  (testing "the pre-existing index guard is untouched"
    (let [r (tools/handle-codebase-map {:command "scan"})]
      (is (index-refusal? r)))))
