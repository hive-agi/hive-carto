;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.identity-test
  "Property + golden tests for cartography.identity.

   The identity ns is FROZEN once shipped — every KG edge in production
   references UUIDs minted by `canonical-uuid`. These tests pin the
   contract: stability, determinism, RFC 4122 v5 format, and bytewise
   golden values for known inputs."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :as tc]
            [hive-carto.cartography.identity :as cid])
  (:import [java.util UUID]))

;; =============================================================================
;; Format
;; =============================================================================

(def ^:private uuid-v5-pattern
  ;; RFC 4122 v5: version nibble = 5; variant high bits = 10 (i.e. [89ab])
  #"[0-9a-f]{8}-[0-9a-f]{4}-5[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}")

(deftest canonical-id-format
  (testing "every canonical-id is a valid RFC 4122 v5 UUID string"
    (doseq [[qn scope] [["a/b" "s"]
                        ["very.deeply.nested.ns/fn-name!" "scope-with-dashes"]
                        ["α/β" "γ"]
                        ["x" ""]]]
      (let [id (cid/canonical-id qn scope)]
        (is (re-matches uuid-v5-pattern id)
            (str "Bad UUID v5 format for [" qn " " scope "]: " id))
        (is (uuid? (UUID/fromString id))
            (str "Not parseable as UUID: " id))))))

;; =============================================================================
;; Determinism
;; =============================================================================

(tc/defspec canonical-id-deterministic 100
  (prop/for-all
   [qn    (gen/fmap (fn [[ns nm]] (str ns "/" nm))
                    (gen/tuple (gen/not-empty gen/string-alphanumeric)
                               (gen/not-empty gen/string-alphanumeric)))
    scope gen/string-alphanumeric]
   (= (cid/canonical-id qn scope)
      (cid/canonical-id qn scope))))

;; =============================================================================
;; Distinct inputs → distinct outputs (no collisions in practice)
;;
;; SHA-1 collisions exist theoretically; the property below is statistical
;; sanity, not cryptographic. We assert nothing accidental: distinct input
;; strings produce distinct canonical-ids.
;; =============================================================================

(tc/defspec canonical-id-distinct-inputs 100
  (prop/for-all
   [a (gen/not-empty gen/string-alphanumeric)
    b (gen/not-empty gen/string-alphanumeric)]
   (or (= a b)
       (not= (cid/canonical-id a "scope")
             (cid/canonical-id b "scope")))))

(tc/defspec canonical-id-distinct-scopes 100
  (prop/for-all
   [scope-a (gen/not-empty gen/string-alphanumeric)
    scope-b (gen/not-empty gen/string-alphanumeric)]
   (or (= scope-a scope-b)
       (not= (cid/canonical-id "fixed.qn/x" scope-a)
             (cid/canonical-id "fixed.qn/x" scope-b)))))

;; =============================================================================
;; Scope coercion
;; =============================================================================

(deftest scope-coercion-stable
  (testing "string and keyword scope produce same id when string-equal"
    (is (= (cid/canonical-id "x/y" "hive-knowledge")
           (cid/canonical-id "x/y" :hive-knowledge))
        "string \"hive-knowledge\" and keyword :hive-knowledge map to the same scope")
    (is (= (cid/canonical-id "x/y" nil)
           (cid/canonical-id "x/y" ""))
        "nil scope is treated as empty-string scope")))

;; =============================================================================
;; Golden — pinned outputs for production-relevant inputs.
;;
;; If any of these change, KG edges in production break. The values here
;; are computed by the spec; do NOT casually update them — instead
;; commit to a migration plan first.
;; =============================================================================

(deftest golden-known-inputs
  (testing "pinned canonical UUIDs for known (qn, scope) pairs"
    (is (= "de7527a8-0090-59bc-b594-48e370a8cd30"
           (cid/canonical-id "hive-knowledge.cartography.scan/scan-project!"
                             "hive-knowledge"))
        "scan-project! in hive-knowledge scope must be stable")
    (is (= "e9909050-d43c-57b4-ac31-a2a06db61ec7"
           (cid/canonical-id "hive-carto.cartography.scan/scan-project!"
                             "hive-carto"))
        "scan-project! in hive-carto scope must be stable")))

;; =============================================================================
;; Canonical edge id — deterministic identity for structural KG edges.
;;
;; The carto scan re-emits the full call/proto graph every run. With a
;; deterministic edge id keyed on (from, to, relation, scope, source-type),
;; re-scans upsert in place instead of appending duplicate rows per scan.
;; FROZEN once shipped, same as canonical-uuid.
;; =============================================================================

(deftest canonical-edge-id-format
  (testing "every canonical-edge-id is a valid RFC 4122 v5 UUID string"
    (let [id (cid/canonical-edge-id "from-uuid" "to-uuid" :depends-on
                                    "hive-mcp" :automated)]
      (is (re-matches uuid-v5-pattern id) (str "Bad UUID v5 format: " id))
      (is (uuid? (UUID/fromString id))))))

(tc/defspec canonical-edge-id-deterministic 100
  (prop/for-all
   [from (gen/not-empty gen/string-alphanumeric)
    to   (gen/not-empty gen/string-alphanumeric)
    rel  (gen/elements [:depends-on :implements])
    scp  gen/string-alphanumeric
    st   (gen/elements [:automated :macroexpanded :runtime-observed])]
   (= (cid/canonical-edge-id from to rel scp st)
      (cid/canonical-edge-id from to rel scp st))))

(deftest canonical-edge-id-source-type-distinct
  (testing "same (from,to,relation,scope) but different source-type ⇒ distinct ids"
    (is (not= (cid/canonical-edge-id "a" "b" :depends-on "s" :automated)
              (cid/canonical-edge-id "a" "b" :depends-on "s" :macroexpanded))
        "AST tier and macroexpand overlay tier must not collide")))

(deftest canonical-edge-id-component-distinct
  (testing "varying any identity component yields a distinct edge id"
    (let [base (cid/canonical-edge-id "a" "b" :depends-on "s" :automated)]
      (is (not= base (cid/canonical-edge-id "x" "b" :depends-on "s" :automated)) "from")
      (is (not= base (cid/canonical-edge-id "a" "x" :depends-on "s" :automated)) "to")
      (is (not= base (cid/canonical-edge-id "a" "b" :implements "s" :automated)) "relation")
      (is (not= base (cid/canonical-edge-id "a" "b" :depends-on "t" :automated)) "scope"))))

(deftest canonical-edge-id-keyword-string-stable
  (testing "keyword and string relation/source-type coerce identically"
    (is (= (cid/canonical-edge-id "a" "b" :depends-on "s" :automated)
           (cid/canonical-edge-id "a" "b" "depends-on" "s" "automated"))
        "string and keyword forms of relation/source-type map to one id")))
