;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.algebra.contracts-test
  "Schema-derived coverage for the patch algebra
   (`hive-carto.artisan.carto.algebra.*`), the pure Collect/Promote core of the
   artisan.carto context.

   Contracts live beside each function (`m/=>`) in the algebra namespaces; the
   shared value-object schemas live in `algebra.schema`. Each
   `deftrifecta-from-schema` below derives a conformance property, a relation
   property and a mutation facet from them; the two golden facets pin the
   seeded outputs of `canonicalize` and `merge-patches`. A
   `deftest-contract-coverage` gate fails when a public fn of the group (or of
   its `algebra` facade) loses its contract.

   Generators draw ops from a SMALL pool of files, qns and namespaces. An
   unconstrained patch generator would almost never collide two ops on one
   resource, which would make the cancellation and conflict relations vacuous."
  (:require [clojure.test.check.generators :as gen]
            [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.carto.algebra.schema :as c]
            [hive-carto.artisan.carto.algebra.anchor :as anchor]
            [hive-carto.artisan.carto.algebra.cancellation :as cancel]
            [hive-carto.artisan.carto.algebra.commute :as commute]
            [hive-carto.artisan.carto.algebra.compose :as compose]
            [hive-carto.artisan.carto.algebra.conflict :as conflict]
            [hive-carto.artisan.carto.algebra.invert :as invert]
            [hive-carto.artisan.carto.algebra.normal-form :as nf]
            [hive-carto.artisan.carto.algebra.project :as project]
            [hive-carto.artisan.carto.algebra.subsumption :as subsumption]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.algebra.laws]))

;; =============================================================================
;; Generators — a small resource pool so ops collide
;; =============================================================================

(def ^:private gen-qn  (gen/elements ["t.a/foo" "t.a/bar" "t.b/baz"]))
(def ^:private gen-file (gen/elements ["/t/a.clj" "/t/b.clj"]))
(def ^:private gen-ns  (gen/elements ["x.y" "x.z"]))
(def ^:private gen-body (gen/elements ["(defn x [] 1)" "(defn x [] 2)"]))

(def ^:private gen-op
  (gen/one-of
   [(gen/fmap #(patch/carto-patch :patch/delete-form {:qn %}) gen-qn)
    (gen/fmap (fn [[f b]] (patch/carto-patch :patch/insert-form {:file f :body b :after nil}))
              (gen/tuple gen-file gen-body))
    (gen/fmap (fn [[q b]] (patch/carto-patch :patch/replace-form {:qn q :new-body b}))
              (gen/tuple gen-qn gen-body))
    (gen/fmap (fn [[f n]] (patch/carto-patch :patch/add-require {:file f :ns n :as nil}))
              (gen/tuple gen-file gen-ns))
    (gen/fmap (fn [[f n]] (patch/carto-patch :patch/remove-require {:file f :ns n}))
              (gen/tuple gen-file gen-ns))
    (gen/fmap (fn [[f b]] (patch/carto-patch :patch/create-file {:file f :ns-form b}))
              (gen/tuple gen-file gen-body))]))

(def ^:private gen-patch
  (gen/one-of
   [(gen/return patch/empty-patch)
    gen-op
    (gen/fmap #(apply patch/concat-patch %) (gen/vector gen-op 0 6))]))

(def ^:private RealPatch
  "A schema-valid CartoPatch that actually carries op payloads."
  [:and {:gen/gen gen-patch} c/Patch])

(def ^:private RealPatches
  [:sequential {:gen/gen (gen/vector gen-patch 0 4)} c/Patch])

(def ^:private RealPatchPair
  [:cat RealPatch RealPatch])

;; =============================================================================
;; canonicalize / simplify  (golden + property + mutation)
;; =============================================================================

;; THEOREM: canonicalize is IDEMPOTENT and never grows a patch.
(hst/deftrifecta-from-schema canonicalize-is-idempotent
  nf/canonicalize
  {:in RealPatch
   :out c/Patch
   :rel (fn [in out]
          (and (= out (nf/canonicalize out))
               (<= (patch/patch-count out) (patch/patch-count in))))
   :golden-path "test/golden/algebra/canonicalize-seeded.edn"
   :n-cases 6
   :num-tests 100})

;; THEOREM: simplify only DROPS ops — every survivor was in the input.
(hst/deftrifecta-from-schema simplify-only-drops
  cancel/simplify
  {:in RealPatch
   :out c/Patch
   :rel (fn [in out]
          (let [before (set (patch/flatten-patch in))]
            (every? before (patch/flatten-patch out))))
   :num-tests 100})

;; =============================================================================
;; conflicts / commute? / merge-patches
;; =============================================================================

;; THEOREM: patches on disjoint resources never conflict.
(hst/deftrifecta-from-schema commuting-patches-do-not-conflict
  conflict/conflicts
  {:in RealPatchPair
   :out [:vector c/Conflict]
   :rel (fn [[a b] out]
          (or (not (commute/commute? a b)) (empty? out)))
   :num-tests 200})

;; THEOREM: merge succeeds IFF there is no conflict, and a failure names them.
(hst/deftrifecta-from-schema merge-is-safe-iff-conflict-free
  compose/merge-patches
  {:in RealPatchPair
   :out c/PatchResult
   :rel (fn [[a b] out]
          (let [cs (conflict/conflicts a b)]
            (if (empty? cs)
              (and (r/ok? out) (nf/equiv? (patch/concat-patch a b) (:patch (:ok out))))
              (and (r/err? out) (= :conflict (:error out)) (= cs (:conflicts out))))))
   :golden-path "test/golden/algebra/merge-seeded.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: commute? is symmetric.
(hst/deftrifecta-from-schema commute-is-symmetric
  commute/commute?
  {:in RealPatchPair
   :out :boolean
   :rel (fn [[a b] out] (= out (commute/commute? b a)))
   :num-tests 200})

;; =============================================================================
;; equiv? / subsumes? / pair-cancels?
;; =============================================================================

;; THEOREM: equivalence is symmetric and a patch is equivalent to its canonical form.
(hst/deftrifecta-from-schema equiv-is-symmetric
  nf/equiv?
  {:in RealPatchPair
   :out :boolean
   :rel (fn [[a b] out]
          (and (= out (nf/equiv? b a))
               (nf/equiv? a (nf/canonicalize a))))
   :num-tests 200})

;; THEOREM: every patch subsumes itself and the empty patch. The relation checks
;; reflexivity and the empty bottom only; it does not claim that mutual
;; subsumption implies equivalence.
(hst/deftrifecta-from-schema subsumes-contains-reflexive-and-empty
  subsumption/subsumes?
  {:in RealPatchPair
   :out :boolean
   :rel (fn [[a _b] _out]
          (and (subsumption/subsumes? a a)
               (subsumption/subsumes? a patch/empty-patch)))
   :num-tests 200})

;; THEOREM: pair-cancels? is symmetric.
(hst/deftrifecta-from-schema pair-cancellation-is-symmetric
  cancel/pair-cancels?
  {:in [:cat {:gen/gen (gen/tuple gen-op gen-op)} c/Patch c/Patch]
   :out :boolean
   :rel (fn [[x y] out] (= out (cancel/pair-cancels? y x)))
   :num-tests 200})

;; =============================================================================
;; invert-syntactic
;; =============================================================================

;; THEOREM: invert-syntactic is total, and an inverse of a require op, when it
;; exists, inverts back to something equivalent to the original.
(hst/deftrifecta-from-schema invert-is-total-and-involutive
  invert/invert-syntactic
  {:in RealPatch
   :out c/PatchResult
   :rel (fn [in out]
          (or (r/err? out)
              (let [back (invert/invert-syntactic (:patch (:ok out)))]
                (or (r/err? back)
                    (nf/equiv? in (:patch (:ok back)))))))
   :num-tests 200})

(deftest invert-reports-the-ops-it-cannot-invert
  (let [op  (patch/carto-patch :patch/replace-form {:qn "t.a/foo" :new-body "v"})
        res (invert/invert-syntactic op)]
    (is (r/err? res))
    (is (= :needs-old-state (:error res)))
    (is (= [op] (:ops res)))))

;; =============================================================================
;; project-by-file / group-by-file
;; =============================================================================

(def ^:private gen-file-set
  "The file filter as a SET or as a VECTOR: `project-by-file` takes either."
  (gen/one-of [(gen/set gen-file {:max-elements 3})
               (gen/vector gen-file 0 3)]))

(defn- op-file [op] (:file (anchor/op-anchor op)))

;; THEOREM: project-by-file keeps exactly the ops anchored in a listed file, in
;; order, and a set filter and a vector filter of the same files agree.
(hst/deftrifecta-from-schema project-keeps-only-listed-files
  project/project-by-file
  {:in [:cat {:gen/gen (gen/tuple gen-patch gen-file-set)}
        c/Patch [:or [:set :string] [:sequential :string]]]
   :out c/Patch
   :rel (fn [[in files] out]
          (let [fs (set files)]
            (and (= (patch/flatten-patch out)
                    (filterv #(contains? fs (op-file %)) (patch/flatten-patch in)))
                 (= out (project/project-by-file in fs))
                 (= out (project/project-by-file in (vec files))))))
   :num-tests 200})

;; THEOREM: group-by-file partitions a patch: every op sits in the bucket of its
;; own file (or ::no-file), and the buckets together hold exactly the input ops.
(hst/deftrifecta-from-schema group-by-file-partitions-the-patch
  project/group-by-file
  {:in RealPatch
   :out [:map-of [:or :string :keyword] c/Patch]
   :rel (fn [in out]
          (and (every? (fn [[k bucket]]
                         (every? #(= k (or (op-file %) :hive-carto.artisan.carto.algebra.project/no-file))
                                 (patch/flatten-patch bucket)))
                       out)
               (= (sort-by pr-str (patch/flatten-patch in))
                  (sort-by pr-str (mapcat (comp patch/flatten-patch val) out)))))
   :num-tests 200})

(deftest project-by-file-accepts-a-set-and-a-sequential
  (let [a (patch/carto-patch :patch/insert-form {:file "/t/a.clj" :body "(defn x [] 1)" :after nil})
        b (patch/carto-patch :patch/insert-form {:file "/t/b.clj" :body "(defn x [] 2)" :after nil})
        whole (patch/concat-patch a b)]
    (is (= [a] (patch/flatten-patch (project/project-by-file whole #{"/t/a.clj"}))))
    (is (= [a] (patch/flatten-patch (project/project-by-file whole ["/t/a.clj"]))))
    (is (= [] (patch/flatten-patch (project/project-by-file whole #{}))))))

;; =============================================================================
;; The gate
;; =============================================================================

(deftest-contract-coverage every-algebra-fn-is-contracted-or-exempt
  {:paths  ["src/hive_carto/artisan/carto/algebra"
            "src/hive_carto/artisan/carto/algebra.clj"]
   :exempt {}})
