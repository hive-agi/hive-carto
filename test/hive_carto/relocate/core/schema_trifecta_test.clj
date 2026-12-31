;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.schema-trifecta-test
  "Free coverage for every value object in relocate.core.schema.

   Each schema is driven through `identity` with :in = :out = the schema, so
   hive-schemas.test synthesizes conformance, relation and mutation facets with
   no hand-written generator or oracle.

   Map schemas carry the mutation facet: a dropped or wrong-typed required key
   MUST be rejected, which proves the schema is tight enough to have teeth.
   Non-map schemas (enums, tuples, constrained strings) derive zero key-mutants
   by construction, so mutation is disabled for them and replaced below by
   explicit rejection assertions — the only thing that gives a scalar schema
   teeth."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [hive-schemas.test :as hst]
            [hive-carto.relocate.core.schema :as schema]))

;; ============================================================================
;; Map schemas — full trifecta, mutation ON
;; ============================================================================

(hst/deftrifecta-from-schema sigma-value
  clojure.core/identity
  {:in schema/Sigma :out schema/Sigma
   :rel (fn [in out] (= in out))
   :mutation true})

(hst/deftrifecta-from-schema repo-ref-value
  clojure.core/identity
  {:in schema/RepoRef :out schema/RepoRef
   :rel (fn [in out] (= in out))
   :mutation true})

(hst/deftrifecta-from-schema relocation-value
  clojure.core/identity
  {:in schema/Relocation :out schema/Relocation
   :rel (fn [in out] (= in out))
   :mutation true})

(hst/deftrifecta-from-schema repo-patch-value
  clojure.core/identity
  {:in schema/RepoPatch :out schema/RepoPatch
   :rel (fn [in out] (= in out))
   :mutation true})

(hst/deftrifecta-from-schema intent-value
  clojure.core/identity
  {:in schema/Intent :out schema/Intent
   :rel (fn [in out] (= in out))
   :mutation true})

(hst/deftrifecta-from-schema plan-input-value
  clojure.core/identity
  {:in schema/PlanInput :out schema/PlanInput
   :rel (fn [in out] (= in out))
   :mutation true})

(hst/deftrifecta-from-schema manifest-value
  clojure.core/identity
  {:in schema/RelocationManifest :out schema/RelocationManifest
   :rel (fn [in out] (= in out))
   :mutation true})

(hst/deftrifecta-from-schema wave-result-value
  clojure.core/identity
  {:in schema/WaveResult :out schema/WaveResult
   :rel (fn [in out] (= in out))
   :mutation true})

;; ============================================================================
;; Non-map schemas — conformance only (zero derivable key-mutants)
;; ============================================================================

(hst/deftrifecta-from-schema ne-string-value
  clojure.core/identity
  {:in schema/NeString :out schema/NeString
   :rel (fn [in out] (= in out)) :mutation false})

(hst/deftrifecta-from-schema ns-name-value
  clojure.core/identity
  {:in schema/NsName :out schema/NsName
   :rel (fn [in out] (= in out)) :mutation false})

(hst/deftrifecta-from-schema prefix-pair-value
  clojure.core/identity
  {:in schema/PrefixPair :out schema/PrefixPair
   :rel (fn [in out] (= in out)) :mutation false})

(hst/deftrifecta-from-schema ns-file-value
  clojure.core/identity
  {:in schema/NsFile :out schema/NsFile
   :rel (fn [in out] (= in out)) :mutation false})

(hst/deftrifecta-from-schema ns-adjacency-value
  clojure.core/identity
  {:in schema/NsAdjacency :out schema/NsAdjacency
   :rel (fn [in out] (= in out)) :mutation false})

(hst/deftrifecta-from-schema rel-kind-value
  clojure.core/identity
  {:in schema/RelKind :out schema/RelKind
   :rel (fn [in out] (= in out)) :mutation false})

(hst/deftrifecta-from-schema mode-value
  clojure.core/identity
  {:in schema/Mode :out schema/Mode
   :rel (fn [in out] (= in out)) :mutation false})

(hst/deftrifecta-from-schema bootstrap-value
  clojure.core/identity
  {:in schema/Bootstrap :out schema/Bootstrap
   :rel (fn [in out] (= in out)) :mutation false})

;; ============================================================================
;; Rejection — the teeth a scalar schema cannot derive
;; ============================================================================

(deftest scalar-schemas-reject-the-values-that-matter
  (testing "a non-empty string schema rejects blank and non-string"
    (is (not (m/validate schema/NeString "")))
    (is (not (m/validate schema/NeString nil)))
    (is (not (m/validate schema/NeString :a)))
    (is (m/validate schema/NeString "x")))

  (testing "RelKind is closed over the six known source classes"
    (is (every? #(m/validate schema/RelKind %) [:clj :cljc :cljs :cljel :edn :opaque]))
    (is (not (m/validate schema/RelKind :md)))
    (is (not (m/validate schema/RelKind "clj")))
    (is (not (m/validate schema/RelKind nil))))

  (testing "Mode admits only :copy in this phase — :retire is not yet buildable"
    (is (m/validate schema/Mode :copy))
    (is (not (m/validate schema/Mode :retire))))

  (testing "Bootstrap distinguishes an existing target from one to create"
    (is (m/validate schema/Bootstrap :existing))
    (is (m/validate schema/Bootstrap :create))
    (is (not (m/validate schema/Bootstrap :bootstrap))))

  (testing "PrefixPair is a 2-tuple of non-empty strings"
    (is (m/validate schema/PrefixPair ["a" "b"]))
    (is (not (m/validate schema/PrefixPair ["a"])))
    (is (not (m/validate schema/PrefixPair ["a" "b" "c"])))
    (is (not (m/validate schema/PrefixPair ["a" ""]))))

  (testing "NsFile carries a NULLABLE ns beside a mandatory file"
    (is (m/validate schema/NsFile [nil "/a/b.edn"]))
    (is (m/validate schema/NsFile ["a.b" "/a/b.clj"]))
    (is (not (m/validate schema/NsFile ["a.b" nil])))))

(deftest map-schemas-are-closed
  (testing "an unknown key is rejected, so a typo can never ride along silently"
    (is (not (m/validate schema/Sigma {:sigma/prefix-map [] :sigma/typo 1})))
    (is (not (m/validate schema/RepoRef
                         {:repo/id :a :repo/root "/r" :repo/source-roots nil :repo/oops 1})))
    (is (not (m/validate schema/Relocation
                         {:rel/from-ns "a" :rel/to-ns "b" :rel/from "/a" :rel/to "/b"
                          :rel/kind :clj :rel/wave 0})))))

(deftest relocation-rejects-a-blank-path
  (testing "an empty target path must never validate — it would spit to the repo root"
    (is (not (m/validate schema/Relocation
                         {:rel/from-ns "a" :rel/to-ns "b" :rel/from "/a" :rel/to "" :rel/kind :clj})))))

;; ============================================================================
;; Export bundle
;; ============================================================================

(deftest schemas-export-is-registrable
  (testing "every exported key maps to a compilable schema"
    (is (seq schema/schemas))
    (is (every? qualified-keyword? (keys schema/schemas)))
    (is (every? #(some? (m/schema %)) (vals schema/schemas))))

  (testing "valid? dispatches through the export bundle"
    (is (schema/valid? :relocate/sigma {:sigma/prefix-map [["a" "b"]]}))
    (is (not (schema/valid? :relocate/sigma {:sigma/prefix-map [["a"]]})))))
