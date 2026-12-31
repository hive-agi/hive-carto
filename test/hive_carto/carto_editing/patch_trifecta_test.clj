;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-trifecta-test
  "Trifecta tests (unit + property + golden) for the CartoPatch ADT.

   Covers:
   - Variant constructors (delete-form, insert-form, replace-form,
     add-require, create-file, alias-def)
   - Structural operations (flatten-patch, concat-patch, empty-patch)
   - Derived queries (patch-count, patch-files, patch-summary)

   Property tests verify monoid laws (associativity, identity) and
   derived-query preservation across concat."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.carto-editing.patch :as patch]))

;; =============================================================================
;; Generators
;; =============================================================================

(def ^:private gen-qn
  (gen/fmap #(str "test.ns/" %) (gen/elements ["foo" "bar" "baz" "qux"])))

(def ^:private gen-file
  (gen/elements ["/tmp/a.clj" "/tmp/b.clj" "/tmp/c.clj"]))

(def ^:private gen-atomic-patch
  (gen/one-of
    [(gen/fmap #(patch/carto-patch :patch/delete-form {:qn %}) gen-qn)
     (gen/fmap #(patch/carto-patch :patch/insert-form {:file % :body "(defn x [] 1)" :after nil})
               gen-file)
     (gen/fmap #(patch/carto-patch :patch/replace-form {:qn (first %) :new-body "(defn y [] 2)"})
               (gen/tuple gen-qn))
     (gen/fmap #(patch/carto-patch :patch/add-require {:file % :ns "other.ns" :as "other"})
               gen-file)
     (gen/fmap #(patch/carto-patch :patch/create-file {:file % :ns-form "(ns new.ns)"})
               gen-file)
     (gen/fmap (fn [[f qn]]
                 (patch/carto-patch :patch/alias-def {:file f :name "foo" :target-qn qn}))
               (gen/tuple gen-file gen-qn))]))

(def ^:private gen-patch
  (gen/recursive-gen
    (fn [inner]
      (gen/fmap #(apply patch/concat-patch %) (gen/vector inner 0 4)))
    gen-atomic-patch))

;; =============================================================================
;; Unit: variant constructors
;; =============================================================================

(deftest variant-constructors
  (testing "->delete-form produces valid data"
    (let [p (patch/carto-patch :patch/delete-form {:qn "ns/fn"})]
      (is (some? p))
      (is (= 1 (patch/patch-count p)))
      (is (= ["ns/fn"] (map :qn (patch/flatten-patch p))))))
  (testing "->insert-form produces valid data"
    (let [p (patch/carto-patch :patch/insert-form {:file "/tmp/a.clj" :body "(defn f [] 1)" :after "g"})]
      (is (some? p))
      (is (= 1 (patch/patch-count p)))
      (is (= #{"/tmp/a.clj"} (patch/patch-files p)))))
  (testing "->replace-form produces valid data"
    (let [p (patch/carto-patch :patch/replace-form {:qn "ns/fn" :new-body "(defn fn [] 2)"})]
      (is (some? p))
      (is (= 1 (patch/patch-count p)))))
  (testing "->add-require produces valid data"
    (let [p (patch/carto-patch :patch/add-require {:file "/tmp/b.clj" :ns "other.ns" :as "other"})]
      (is (some? p))
      (is (= #{"/tmp/b.clj"} (patch/patch-files p)))))
  (testing "->create-file produces valid data"
    (let [p (patch/carto-patch :patch/create-file {:file "/tmp/c.clj" :ns-form "(ns new.ns)"})]
      (is (some? p))
      (is (= #{"/tmp/c.clj"} (patch/patch-files p)))))
  (testing "->alias-def produces valid data"
    (let [p (patch/carto-patch :patch/alias-def {:file "/tmp/a.clj" :name "foo" :target-qn "new.ns/foo"})]
      (is (some? p))
      (is (= 1 (patch/patch-count p))))))

;; =============================================================================
;; Unit: flatten-patch
;; =============================================================================

(deftest flatten-patch-unit
  (testing "flatten on atomic op returns [op]"
    (let [op (patch/carto-patch :patch/delete-form {:qn "ns/fn"})
          flat (patch/flatten-patch op)]
      (is (vector? flat))
      (is (= 1 (count flat)))
      (is (= op (first flat)))))
  (testing "flatten on concat returns flattened vec in order"
    (let [a (patch/carto-patch :patch/delete-form {:qn "ns/a"})
          b (patch/carto-patch :patch/insert-form {:file "/tmp/b.clj" :body "(defn b [] 1)" :after nil})
          c (patch/carto-patch :patch/replace-form {:qn "ns/c" :new-body "(defn c [] 2)"})
          combined (patch/concat-patch a b c)
          flat (patch/flatten-patch combined)]
      (is (= 3 (count flat)))
      (is (= (patch/flatten-patch a) [(first flat)]))
      (is (= (patch/flatten-patch b) [(second flat)]))
      (is (= (patch/flatten-patch c) [(nth flat 2)]))))
  (testing "flatten on nested concats flattens fully"
    (let [a (patch/carto-patch :patch/delete-form {:qn "ns/a"})
          b (patch/carto-patch :patch/delete-form {:qn "ns/b"})
          c (patch/carto-patch :patch/delete-form {:qn "ns/c"})
          nested (patch/concat-patch a (patch/concat-patch b c))
          flat (patch/flatten-patch nested)]
      (is (= 3 (count flat)))))
  (testing "flatten strips empty patches"
    (let [a (patch/carto-patch :patch/delete-form {:qn "ns/a"})
          combined (patch/concat-patch patch/empty-patch a patch/empty-patch)
          flat (patch/flatten-patch combined)]
      (is (= 1 (count flat)))
      (is (= (patch/flatten-patch a) flat)))))

;; =============================================================================
;; Unit: concat-patch with empty-patch (monoid identity)
;; =============================================================================

(deftest concat-with-empty-identity
  (let [a (patch/carto-patch :patch/delete-form {:qn "ns/fn"})
        e patch/empty-patch]
    (testing "left identity: concat(empty, x) flattens to x"
      (is (= (patch/flatten-patch a)
             (patch/flatten-patch (patch/concat-patch e a)))))
    (testing "right identity: concat(x, empty) flattens to x"
      (is (= (patch/flatten-patch a)
             (patch/flatten-patch (patch/concat-patch a e)))))))

;; =============================================================================
;; Unit: patch-count
;; =============================================================================

(deftest patch-count-unit
  (testing "count for single op is 1"
    (is (= 1 (patch/patch-count (patch/carto-patch :patch/delete-form {:qn "ns/a"})))))
  (testing "count for empty patch is 0"
    (is (= 0 (patch/patch-count patch/empty-patch))))
  (testing "count for nested patches is correct"
    (let [a (patch/carto-patch :patch/delete-form {:qn "ns/a"})
          b (patch/carto-patch :patch/insert-form {:file "/tmp/b.clj" :body "(defn b [] 1)" :after nil})
          c (patch/carto-patch :patch/replace-form {:qn "ns/c" :new-body "(defn c [] 2)"})
          nested (patch/concat-patch a (patch/concat-patch b c))]
      (is (= 3 (patch/patch-count nested))))))

;; =============================================================================
;; Unit: patch-files
;; =============================================================================

(deftest patch-files-unit
  (testing "extracts all unique file paths"
    (let [a (patch/carto-patch :patch/insert-form {:file "/tmp/a.clj" :body "(defn a [] 1)" :after nil})
          b (patch/carto-patch :patch/add-require {:file "/tmp/b.clj" :ns "x" :as "x"})
          c (patch/carto-patch :patch/insert-form {:file "/tmp/a.clj" :body "(defn c [] 2)" :after nil})
          combined (patch/concat-patch a b c)]
      (is (= #{"/tmp/a.clj" "/tmp/b.clj"} (patch/patch-files combined)))))
  (testing "empty patch yields empty set"
    (is (= #{} (patch/patch-files patch/empty-patch)))))

;; =============================================================================
;; Unit: patch-summary
;; =============================================================================

(deftest patch-summary-unit
  (testing "returns correct counts by op type"
    (let [d1 (patch/carto-patch :patch/delete-form {:qn "ns/a"})
          d2 (patch/carto-patch :patch/delete-form {:qn "ns/b"})
          ins (patch/carto-patch :patch/insert-form {:file "/tmp/a.clj" :body "(defn x [] 1)" :after nil})
          rep (patch/carto-patch :patch/replace-form {:qn "ns/c" :new-body "(defn c [] 2)"})
          combined (patch/concat-patch d1 d2 ins rep)
          summary (patch/patch-summary combined)]
      (is (map? summary))
      (is (= 4 (:ops summary))))))

;; =============================================================================
;; Property tests — monoid laws
;; =============================================================================

;; ---------------------------------------------------------------------------
;; Invariant A: Monoid associativity
;;   flatten(concat(a, concat(b, c))) = flatten(concat(concat(a, b), c))
;; ---------------------------------------------------------------------------

(tc/defspec monoid-associativity 200
  (prop/for-all [a gen-patch
                 b gen-patch
                 c gen-patch]
    (= (patch/flatten-patch (patch/concat-patch a (patch/concat-patch b c)))
       (patch/flatten-patch (patch/concat-patch (patch/concat-patch a b) c)))))

;; ---------------------------------------------------------------------------
;; Invariant B: Monoid identity
;;   flatten(concat(empty, x)) = flatten(x) = flatten(concat(x, empty))
;; ---------------------------------------------------------------------------

(tc/defspec monoid-identity 200
  (prop/for-all [x gen-patch]
    (let [flat (patch/flatten-patch x)
          e    patch/empty-patch]
      (and (= flat (patch/flatten-patch (patch/concat-patch e x)))
           (= flat (patch/flatten-patch (patch/concat-patch x e)))))))

;; ---------------------------------------------------------------------------
;; Invariant C: Count preservation
;;   patch-count(concat(a, b)) = patch-count(a) + patch-count(b)
;; ---------------------------------------------------------------------------

(tc/defspec count-preservation 200
  (prop/for-all [a gen-patch
                 b gen-patch]
    (= (patch/patch-count (patch/concat-patch a b))
       (+ (patch/patch-count a) (patch/patch-count b)))))

;; ---------------------------------------------------------------------------
;; Invariant D: Files union
;;   patch-files(concat(a, b)) = union(patch-files(a), patch-files(b))
;; ---------------------------------------------------------------------------

(tc/defspec files-union 200
  (prop/for-all [a gen-patch
                 b gen-patch]
    (= (patch/patch-files (patch/concat-patch a b))
       (set/union (patch/patch-files a) (patch/patch-files b)))))

;; =============================================================================
;; Golden tests
;; =============================================================================

(def ^:private golden-3op-patch
  (patch/concat-patch
    (patch/carto-patch :patch/delete-form {:qn "app.core/old-fn"})
    (patch/carto-patch :patch/insert-form {:file "/src/app/core.clj"
                          :body "(defn new-fn [] :ok)"
                          :after "helper"})
    (patch/carto-patch :patch/add-require {:file "/src/app/core.clj"
                          :ns "app.utils"
                          :as "utils"})))

(def ^:private golden-nested-patch
  (patch/concat-patch
    (patch/concat-patch
      (patch/carto-patch :patch/delete-form {:qn "app.core/a"})
      (patch/carto-patch :patch/delete-form {:qn "app.core/b"}))
    (patch/concat-patch
      (patch/carto-patch :patch/replace-form {:qn "app.core/c" :new-body "(defn c [] 3)"})
      (patch/concat-patch
        (patch/carto-patch :patch/create-file {:file "/src/app/new.clj" :ns-form "(ns app.new)"})
        (patch/carto-patch :patch/alias-def {:file "/src/app/core.clj"
                            :name "a"
                            :target-qn "app.new/a"})))))

(deftest-golden patch-flatten-3op
  "test/golden/carto-editing/patch-flatten-3op.edn"
  (let [flat (patch/flatten-patch golden-3op-patch)]
    {:count      (count flat)
     :op-count   (patch/patch-count golden-3op-patch)
     :files      (patch/patch-files golden-3op-patch)
     :flat-count (count flat)}))

(deftest-golden patch-nested-summary
  "test/golden/carto-editing/patch-nested-summary.edn"
  (let [summary (patch/patch-summary golden-nested-patch)]
    {:summary    summary
     :total-ops  (patch/patch-count golden-nested-patch)
     :files      (patch/patch-files golden-nested-patch)
     :flat-count (count (patch/flatten-patch golden-nested-patch))}))
