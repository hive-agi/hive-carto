;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-algebra-trifecta-test
  "Trifecta tests (unit + property + golden) for the U2.2 Patch Algebra
   layer (`hive-carto.carto-editing.patch-algebra`).

   Covers:
     - addressing (`op-anchor`)
     - canonical form / simplify / equiv?
     - commute? / conflicts / merge-patches
     - project-by-file / group-by-file
     - subsumes?
     - invert-syntactic (round-trip on require pair, err on
       state-needing ops)

   Property-tested invariants:
     - canonicalize is idempotent
     - equiv? is reflexive + symmetric
     - merge with empty-patch is identity
     - commute? implies no conflicts"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-algebra :as alg]))

;; =============================================================================
;; Generators (kept local — independent of patch_trifecta_test ns)
;; =============================================================================

(def ^:private gen-qn
  (gen/fmap #(str "test.ns/" %) (gen/elements ["foo" "bar" "baz" "qux"])))

(def ^:private gen-file
  (gen/elements ["/tmp/a.clj" "/tmp/b.clj" "/tmp/c.clj"]))

(def ^:private gen-atomic-patch
  (gen/one-of
   [(gen/fmap #(patch/carto-patch :patch/delete-form {:qn %}) gen-qn)
    (gen/fmap #(patch/carto-patch :patch/insert-form
                                  {:file % :body "(defn x [] 1)" :after nil})
              gen-file)
    (gen/fmap #(patch/carto-patch :patch/replace-form
                                  {:qn % :new-body "(defn y [] 2)"})
              gen-qn)
    (gen/fmap #(patch/carto-patch :patch/add-require
                                  {:file % :ns "other.ns" :as "other"})
              gen-file)
    (gen/fmap #(patch/carto-patch :patch/remove-require
                                  {:file % :ns "other.ns"})
              gen-file)
    (gen/fmap #(patch/carto-patch :patch/create-file
                                  {:file % :ns-form "(ns new.ns)"})
              gen-file)
    (gen/fmap (fn [[f qn]]
                (patch/carto-patch :patch/alias-def
                                   {:file f :name "foo" :target-qn qn
                                    :visibility :private :anchor-before nil}))
              (gen/tuple gen-file gen-qn))]))

(def ^:private gen-patch
  (gen/recursive-gen
   (fn [inner]
     (gen/fmap #(apply patch/concat-patch %) (gen/vector inner 0 4)))
   gen-atomic-patch))

;; =============================================================================
;; op-anchor
;; =============================================================================

(deftest op-anchor-variants
  (testing ":patch/delete-form anchor exposes qn + file"
    (let [op (patch/carto-patch :patch/delete-form {:qn "ns/fn"})]
      (is (= {:variant :delete-form :qn "ns/fn" :file nil}
             (alg/op-anchor op)))))
  (testing ":patch/insert-form anchor exposes file"
    (let [op (patch/carto-patch :patch/insert-form
                                {:file "/tmp/a.clj" :body "(defn x [] 1)" :after nil})]
      (is (= {:variant :insert-form :file "/tmp/a.clj"}
             (alg/op-anchor op)))))
  (testing ":patch/replace-form anchor exposes qn + file"
    (let [op (patch/carto-patch :patch/replace-form
                                {:qn "ns/fn" :new-body "(defn fn [] 2)"})]
      (is (= {:variant :replace-form :qn "ns/fn" :file nil}
             (alg/op-anchor op)))))
  (testing ":patch/add-require anchor exposes file + ns"
    (let [op (patch/carto-patch :patch/add-require
                                {:file "/tmp/a.clj" :ns "x.y" :as nil})]
      (is (= {:variant :add-require :file "/tmp/a.clj" :ns "x.y"}
             (alg/op-anchor op)))))
  (testing ":patch/remove-require anchor exposes file + ns"
    (let [op (patch/carto-patch :patch/remove-require
                                {:file "/tmp/a.clj" :ns "x.y"})]
      (is (= {:variant :remove-require :file "/tmp/a.clj" :ns "x.y"}
             (alg/op-anchor op)))))
  (testing ":patch/create-file anchor exposes file"
    (let [op (patch/carto-patch :patch/create-file
                                {:file "/tmp/a.clj" :ns-form "(ns a)"})]
      (is (= {:variant :create-file :file "/tmp/a.clj"}
             (alg/op-anchor op)))))
  (testing ":patch/alias-def anchor exposes file + name + qn"
    (let [op (patch/carto-patch :patch/alias-def
                                {:file "/tmp/a.clj" :name "foo"
                                 :target-qn "x.y/foo"
                                 :visibility :private
                                 :anchor-before nil})]
      (is (= {:variant :alias-def :file "/tmp/a.clj"
              :name "foo" :qn "x.y/foo"}
             (alg/op-anchor op)))))
  (testing ":patch/insert-declare joins names into anchor :name"
    (let [op (patch/carto-patch :patch/insert-declare
                                {:file "/tmp/a.clj"
                                 :names ["foo" "bar"]
                                 :after-ns? true})]
      (is (= {:variant :insert-declare :file "/tmp/a.clj" :name "foo,bar"}
             (alg/op-anchor op)))))
  (testing ":patch/empty and :patch/concat have nil anchor"
    (is (nil? (alg/op-anchor patch/empty-patch)))
    (is (nil? (alg/op-anchor (patch/concat-patch
                              (patch/carto-patch :patch/delete-form
                                                 {:qn "a/b"})
                              (patch/carto-patch :patch/delete-form
                                                 {:qn "a/c"})))))))

;; =============================================================================
;; canonicalize / simplify
;; =============================================================================

(deftest canonicalize-idempotent-unit
  (let [p (patch/concat-patch
           (patch/carto-patch :patch/delete-form {:qn "ns/c"})
           (patch/carto-patch :patch/delete-form {:qn "ns/a"})
           (patch/carto-patch :patch/delete-form {:qn "ns/b"}))]
    (is (= (alg/canonicalize p)
           (alg/canonicalize (alg/canonicalize p))))))

(deftest simplify-drops-add-remove-require-pair
  (let [p (patch/concat-patch
           (patch/carto-patch :patch/add-require
                              {:file "a.clj" :ns "x.y" :as nil})
           (patch/carto-patch :patch/remove-require
                              {:file "a.clj" :ns "x.y"}))
        s (alg/simplify p)]
    (is (= 0 (patch/patch-count s)))))

(deftest simplify-keeps-last-replace-form
  (let [p (patch/concat-patch
           (patch/carto-patch :patch/replace-form
                              {:qn "a/x" :new-body "v1"})
           (patch/carto-patch :patch/replace-form
                              {:qn "a/x" :new-body "v2"})
           (patch/carto-patch :patch/replace-form
                              {:qn "a/x" :new-body "v3"}))
        s (alg/simplify p)
        flat (patch/flatten-patch s)]
    (is (= 1 (count flat)))
    (is (= "v3" (:new-body (first flat))))))

;; =============================================================================
;; equiv?
;; =============================================================================

(deftest equiv?-reorders-disjoint-ops
  (let [a (patch/carto-patch :patch/delete-form {:qn "x.a/foo"})
        b (patch/carto-patch :patch/delete-form {:qn "x.b/bar"})]
    (is (alg/equiv? (patch/concat-patch a b)
                    (patch/concat-patch b a)))))

;; =============================================================================
;; commute?
;; =============================================================================

(deftest commute?-disjoint-files
  (let [a (patch/carto-patch :patch/insert-form
                             {:file "/tmp/a.clj" :body "(defn x [] 1)" :after nil})
        b (patch/carto-patch :patch/insert-form
                             {:file "/tmp/b.clj" :body "(defn y [] 2)" :after nil})]
    (is (true? (alg/commute? a b)))))

(deftest commute?-shared-qn
  (let [a (patch/carto-patch :patch/replace-form
                             {:qn "ns/fn" :new-body "v1"})
        b (patch/carto-patch :patch/replace-form
                             {:qn "ns/fn" :new-body "v2"})]
    (is (false? (alg/commute? a b)))))

;; =============================================================================
;; conflicts
;; =============================================================================

(deftest conflicts-replace-replace
  (let [a (patch/carto-patch :patch/replace-form {:qn "ns/fn" :new-body "v1"})
        b (patch/carto-patch :patch/replace-form {:qn "ns/fn" :new-body "v2"})
        cs (alg/conflicts a b)]
    (is (= 1 (count cs)))
    (is (= :replace-replace (:type (first cs))))))

(deftest conflicts-delete-then-mutate
  (let [a (patch/carto-patch :patch/delete-form  {:qn "ns/fn"})
        b (patch/carto-patch :patch/replace-form {:qn "ns/fn" :new-body "v"})
        cs (alg/conflicts a b)
        ts (set (map :type cs))]
    (is (contains? ts :delete-then-mutate))
    (is (contains? ts :delete-after-replace))))

(deftest conflicts-replace-after-delete
  (let [a (patch/carto-patch :patch/replace-form {:qn "ns/fn" :new-body "v"})
        b (patch/carto-patch :patch/delete-form  {:qn "ns/fn"})
        cs (alg/conflicts a b)]
    (is (some #(= :replace-after-delete (:type %)) cs))))

(deftest conflicts-require-oscillation
  (let [a (patch/carto-patch :patch/add-require    {:file "a.clj" :ns "x.y" :as nil})
        b (patch/carto-patch :patch/remove-require {:file "a.clj" :ns "x.y"})
        cs (alg/conflicts a b)]
    (is (= 1 (count cs)))
    (is (= :require-oscillation (:type (first cs))))))

(deftest conflicts-create-file-collision
  (let [a (patch/carto-patch :patch/create-file
                             {:file "/tmp/a.clj" :ns-form "(ns a.v1)"})
        b (patch/carto-patch :patch/create-file
                             {:file "/tmp/a.clj" :ns-form "(ns a.v2)"})
        cs (alg/conflicts a b)]
    (is (= 1 (count cs)))
    (is (= :create-file-collision (:type (first cs))))))

(deftest conflicts-empty-when-disjoint
  (let [a (patch/carto-patch :patch/delete-form {:qn "x/a"})
        b (patch/carto-patch :patch/delete-form {:qn "y/b"})]
    (is (= [] (alg/conflicts a b)))))

;; =============================================================================
;; merge-patches
;; =============================================================================

(deftest merge-patches-ok-on-commuting
  (let [a (patch/carto-patch :patch/delete-form {:qn "x/a"})
        b (patch/carto-patch :patch/delete-form {:qn "y/b"})
        res (alg/merge-patches a b)]
    (is (r/ok? res))
    (is (= 2 (patch/patch-count (:patch (:ok res)))))))

(deftest merge-patches-err-on-replace-replace
  (let [a (patch/carto-patch :patch/replace-form {:qn "ns/fn" :new-body "v1"})
        b (patch/carto-patch :patch/replace-form {:qn "ns/fn" :new-body "v2"})
        res (alg/merge-patches a b)]
    (is (r/err? res))
    (is (= :conflict (:error res)))
    (is (seq (:conflicts res)))))

;; =============================================================================
;; project-by-file / group-by-file
;; =============================================================================

(deftest project-by-file-filters
  (let [a (patch/carto-patch :patch/insert-form
                             {:file "/tmp/a.clj" :body "(defn x [] 1)" :after nil})
        b (patch/carto-patch :patch/insert-form
                             {:file "/tmp/b.clj" :body "(defn y [] 2)" :after nil})
        c (patch/carto-patch :patch/delete-form {:qn "ns/fn"}) ;; no :file
        whole (patch/concat-patch a b c)
        proj  (alg/project-by-file whole #{"/tmp/a.clj"})]
    (is (= 1 (patch/patch-count proj)))
    (is (= #{"/tmp/a.clj"} (patch/patch-files proj)))))

(deftest group-by-file-round-trips
  (let [a (patch/carto-patch :patch/insert-form
                             {:file "/tmp/a.clj" :body "(defn x [] 1)" :after nil})
        b (patch/carto-patch :patch/insert-form
                             {:file "/tmp/b.clj" :body "(defn y [] 2)" :after nil})
        whole (patch/concat-patch a b)
        groups (alg/group-by-file whole)
        rebuilt (apply patch/concat-patch (vals groups))]
    (is (alg/equiv? whole rebuilt))
    (is (= #{"/tmp/a.clj" "/tmp/b.clj"} (set (keys groups))))))

;; =============================================================================
;; subsumes?
;; =============================================================================

(deftest subsumes?-reflexive
  (let [a (patch/concat-patch
           (patch/carto-patch :patch/delete-form {:qn "x/a"})
           (patch/carto-patch :patch/delete-form {:qn "y/b"}))]
    (is (true? (alg/subsumes? a a)))))

(deftest subsumes?-false-when-extra-op
  (let [a (patch/carto-patch :patch/delete-form {:qn "x/a"})
        b (patch/concat-patch
           (patch/carto-patch :patch/delete-form {:qn "x/a"})
           (patch/carto-patch :patch/delete-form {:qn "y/b"}))]
    (is (true? (alg/subsumes? b a)))
    (is (false? (alg/subsumes? a b)))))

;; =============================================================================
;; invert-syntactic
;; =============================================================================

(deftest invert-syntactic-round-trip-require-pair
  (let [add (patch/carto-patch :patch/add-require
                               {:file "a.clj" :ns "x.y" :as nil})
        inv1 (alg/invert-syntactic add)
        inv2 (alg/invert-syntactic (:patch (:ok inv1)))]
    (is (r/ok? inv1))
    (is (r/ok? inv2))
    (is (alg/equiv? add (:patch (:ok inv2))))))

(deftest invert-syntactic-err-for-replace-form
  (let [op (patch/carto-patch :patch/replace-form
                              {:qn "ns/fn" :new-body "v"})
        res (alg/invert-syntactic op)]
    (is (r/err? res))
    (is (= :needs-old-state (:error res)))
    (is (= 1 (count (:ops res))))))

(deftest invert-syntactic-empty
  (let [res (alg/invert-syntactic patch/empty-patch)]
    (is (r/ok? res))
    (is (= 0 (patch/patch-count (:patch (:ok res)))))))

;; =============================================================================
;; Property tests
;; =============================================================================

(tc/defspec canonicalize-idempotent 100
  (prop/for-all [p gen-patch]
    (= (alg/canonicalize p)
       (alg/canonicalize (alg/canonicalize p)))))

(tc/defspec equiv-reflexive 100
  (prop/for-all [p gen-patch]
    (alg/equiv? p p)))

(tc/defspec equiv-symmetric 100
  (prop/for-all [a gen-patch
                 b gen-patch]
    (= (alg/equiv? a b) (alg/equiv? b a))))

(tc/defspec merge-with-empty-identity 100
  (prop/for-all [p gen-patch]
    (let [res (alg/merge-patches p patch/empty-patch)]
      (and (r/ok? res)
           (alg/equiv? p (:patch (:ok res)))))))

(tc/defspec commute-implies-no-conflict 100
  (prop/for-all [a gen-patch
                 b gen-patch]
    (or (not (alg/commute? a b))
        (empty? (alg/conflicts a b)))))

;; =============================================================================
;; Golden
;; =============================================================================

(def ^:private golden-input
  (patch/concat-patch
   (patch/carto-patch :patch/replace-form
                      {:qn "app.core/x" :new-body "(defn x [] 1)"})
   (patch/carto-patch :patch/replace-form
                      {:qn "app.core/x" :new-body "(defn x [] 2)"})
   (patch/carto-patch :patch/add-require
                      {:file "/src/app/core.clj" :ns "x.y" :as nil})
   (patch/carto-patch :patch/remove-require
                      {:file "/src/app/core.clj" :ns "x.y"})
   (patch/carto-patch :patch/delete-form
                      {:qn "app.core/old"})))

(deftest-golden algebra-canonicalize-3op
  "test/golden/carto-editing/patch-algebra-canonicalize-3op.edn"
  {:flat (mapv #(select-keys % [:adt/variant :qn :file :ns :name :as
                                :new-body :body :after :ns-form
                                :target-qn :visibility :anchor-before
                                :names :after-ns?])
               (patch/flatten-patch (alg/canonicalize golden-input)))})
