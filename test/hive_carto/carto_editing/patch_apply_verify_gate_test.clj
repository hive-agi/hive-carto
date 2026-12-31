;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-apply-verify-gate-test
  "Truth table for the isomorphism-gate admission decision.

   `verify-gated?` is the one predicate `apply-patch!` consults before running
   verify-isomorphism: a :scope names the graph to verify against, and the
   caller may opt out explicitly. An ABSENT flag must leave the gate armed — a
   silently skipped gate is worse than a false positive."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.patch-apply :as pa]))

(deftest verify-gate-needs-a-scope
  (testing "no scope — there is no graph to verify against"
    (is (false? (pa/verify-gated? {})))
    (is (false? (pa/verify-gated? {:scope nil})))
    (is (false? (pa/verify-gated? {:verify? true}))))
  (testing "a scope alone arms the gate"
    (is (true? (pa/verify-gated? {:scope "hive-carto"})))))

(deftest verify-gate-honours-an-explicit-opt-out
  (testing "either spelling of the opt-out disarms the gate"
    (is (false? (pa/verify-gated? {:scope "hive-carto" :skip-verify? true})))
    (is (false? (pa/verify-gated? {:scope "hive-carto" :verify? false}))))
  (testing "an opt-out that is not asserted leaves the gate armed"
    (is (true? (pa/verify-gated? {:scope "hive-carto" :skip-verify? false})))
    (is (true? (pa/verify-gated? {:scope "hive-carto" :skip-verify? nil})))
    (is (true? (pa/verify-gated? {:scope "hive-carto" :verify? nil})))
    (is (true? (pa/verify-gated? {:scope "hive-carto" :verify? true})))))

(deftest verify-gate-is-disarmed-by-an-explicit-root
  (testing "an explicit :root names a tree the scope's KG index does not
            describe, so the gate would verify the WRONG graph"
    (is (false? (pa/verify-gated? {:scope "hive-carto" :root "/tmp/wt"}))))
  (testing "a root that is not asserted leaves the gate armed -- an unusable
            root must never read as 'skip verification'"
    (is (true? (pa/verify-gated? {:scope "hive-carto" :root nil})))
    (is (true? (pa/verify-gated? {:scope "hive-carto" :root ""})))
    (is (true? (pa/verify-gated? {:scope "hive-carto" :root "   "})))
    (is (true? (pa/verify-gated? {:scope "hive-carto" :root :not-a-string})))))

(defn- temp-dir
  "An absolute, existing temp directory path — resolves through scope->project-dir
   verbatim (rule 1), so the gate's on-scope comparison is deterministic."
  [prefix]
  (str (java.nio.file.Files/createTempDirectory
        prefix (make-array java.nio.file.attribute.FileAttribute 0))))

(deftest verify-gate-stays-armed-when-root-is-the-scopes-own-project-root
  (testing "a :root that canonicalizes to the scope's OWN project root does NOT
            disarm the gate — the scoped index describes that tree, so a caller
            being explicit about containment does not silently lose verification"
    (let [dir (temp-dir "vgate-onscope")]
      (is (true? (pa/verify-gated? {:scope dir :root dir})))
      (is (false? (pa/off-scope-root? {:scope dir :root dir})))))
  (testing "a :root that differs from the scope's project root still disarms —
            that tree the scoped index cannot describe"
    (let [scope (temp-dir "vgate-scope")
          root  (temp-dir "vgate-wt")]
      (is (false? (pa/verify-gated? {:scope scope :root root})))
      (is (true? (pa/off-scope-root? {:scope scope :root root})))))
  (testing "an unresolvable root cannot be shown on-scope, so it stays disarmed"
    (let [scope (temp-dir "vgate-scope")]
      (is (false? (pa/verify-gated? {:scope scope :root (str scope "/no-such")}))))))
