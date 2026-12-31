;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.sigma-trifecta-test
  "Sigma — the invertible, longest-prefix-first, token-boundary-aware rename.

   The headline is INVERTIBILITY, proven as a property rather than asserted on
   examples: it is what later makes post = sigma(pre) verification and undo
   possible, so a counterexample here is a corrupted-undo bug in phase 3.

   Invertibility is conditional, and the condition is not enforced by the code.
   `roundtrip-*` proves the guarantee over sigmas that meet it;
   `invertibility-preconditions` pins the two input shapes that break it."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [hive-carto.relocate.core.schema :as schema]
            [hive-carto.relocate.core.sigma :as sigma]))

;; ============================================================================
;; Generators — sigmas that actually satisfy the invertibility precondition
;; ============================================================================

(def ^:private gen-tail-seg
  (gen/elements ["core" "util" "impl" "a-b" "scan"]))

(def ^:private gen-family-idx (gen/elements [0 1 2 3]))

(defn- family-renames
  "Renames for family `i`: a base prefix and a NESTED one, so longest-prefix
   selection is exercised inside the invertibility property. From-prefixes live
   under `s<i>`, to-prefixes under `t<i>` — disjoint families, injective map."
  [i]
  [[(str "s" i) (str "t" i)]
   [(str "s" i ".deep") (str "t" i ".deep")]])

(def ^:private gen-sigma-and-domain-ns
  "A [sigma ns] pair where `ns` is guaranteed to lie in sigma's domain."
  (gen/let [idxs (gen/not-empty (gen/vector gen-family-idx 1 4))
            pick gen-family-idx
            deep gen/boolean
            tail (gen/vector gen-tail-seg 0 3)]
    (let [fams (vec (distinct (conj (vec idxs) pick)))
          s    (sigma/prefix-sigma (into {} (mapcat family-renames) fams))
          base (str "s" pick (when deep ".deep"))
          ns   (clojure.string/join "." (cons base tail))]
      [s ns])))

;; ============================================================================
;; THEOREM: over a disjoint, injective sigma, the inverse undoes the rename
;; exactly — for every namespace in the domain.
;; ============================================================================

(defspec roundtrip-through-inverse-is-identity 400
  (prop/for-all [[s ns] gen-sigma-and-domain-ns]
    (= ns (sigma/apply-sigma (sigma/invert-sigma s) (sigma/apply-sigma s ns)))))

(defspec roundtrip-actually-moved-the-namespace 400
  (prop/for-all [[s ns] gen-sigma-and-domain-ns]
    ;; Guards the property above against vacuity: a sigma that renamed nothing
    ;; would satisfy the roundtrip trivially.
    (not= ns (sigma/apply-sigma s ns))))

(defspec text-roundtrip-through-inverse-is-identity 300
  (prop/for-all [[s ns] gen-sigma-and-domain-ns]
    (let [text (str "(ns " ns ")\n(:require [" ns ".core :as c])\n" ns "/f ::" ns "/k")]
      (= text (sigma/rewrite-text (sigma/invert-sigma s)
                                  (sigma/rewrite-text s text))))))

(defspec apply-sigma-is-total-and-schema-conformant 300
  (prop/for-all [[s ns] gen-sigma-and-domain-ns]
    (and (m/validate schema/Sigma s)
         (m/validate schema/Sigma (sigma/invert-sigma s))
         (string? (sigma/apply-sigma s ns)))))

(defspec rewrite-text-is-idempotent-for-a-disjoint-sigma 300
  (prop/for-all [[s ns] gen-sigma-and-domain-ns]
    (let [text (str "(ns " ns ")\n" ns ".core/f\n")
          once (sigma/rewrite-text s text)]
      (= once (sigma/rewrite-text s once)))))

;; ============================================================================
;; The precondition invertibility silently depends on
;; ============================================================================

(deftest invertibility-preconditions
  (testing "NON-INJECTIVE sigma: two from-prefixes collapsing onto one to-prefix
            cannot be undone — the inverse cannot know which source to restore,
            so the constructor refuses it outright"
    (let [raw {:sigma/prefix-map [["aa" "zz"] ["bb" "zz"]]}
          rt  #(sigma/apply-sigma (sigma/invert-sigma raw) (sigma/apply-sigma raw %))]
      (is (= "aa" (rt "aa")))
      (is (not= "bb" (rt "bb"))
          "the roundtrip really does lose the second from-prefix")
      (is (false? (sigma/invertible? raw)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not invertible"
                            (sigma/prefix-sigma {"aa" "zz" "bb" "zz"}))
          "a non-injective sigma must never reach phase-3 undo")))

  (testing "OVERLAPPING FAMILIES: a namespace already living under a to-prefix is
            dragged into the source namespace by the inverse. This is a property
            of the TARGET REPO's contents, not of sigma, so `invertible?` cannot
            and does not reject it — the apply-side must check the target."
    (let [s (sigma/prefix-sigma {"alpha" "beta"})
          rt #(sigma/apply-sigma (sigma/invert-sigma s) (sigma/apply-sigma s %))]
      (is (= "alpha.x" (rt "alpha.x")))
      (is (not= "beta.x" (rt "beta.x"))
          "undo is only sound when the target repo has no namespace under the to-prefix"))))

;; ============================================================================
;; Longest-prefix-wins
;; ============================================================================

(deftest longest-prefix-wins
  (let [s (sigma/prefix-sigma {"hive-carto" "A" "hive-carto.relocate" "B"})]
    (testing "construction orders the prefix-map longest from-prefix first"
      (is (= [["hive-carto.relocate" "B"] ["hive-carto" "A"]] (:sigma/prefix-map s))))
    (testing "the most specific prefix claims the namespace"
      (is (= "B.core" (sigma/apply-sigma s "hive-carto.relocate.core")))
      (is (= "A.other" (sigma/apply-sigma s "hive-carto.other")))
      (is (= "A" (sigma/apply-sigma s "hive-carto"))))
    (testing "at most one pair applies — no cascade"
      (is (= "B.core A.other hive-cartoX"
             (sigma/rewrite-text s "hive-carto.relocate.core hive-carto.other hive-cartoX"))))))

(deftest chained-sigma-does-not-cascade
  (testing "with a->b and b->c, a rewritten region is never rescanned"
    (let [s (sigma/prefix-sigma {"aa" "bb" "bb" "cc"})]
      (is (= "bb.x cc.y bb cc" (sigma/rewrite-text s "aa.x bb.y aa bb"))))))

;; ============================================================================
;; Token boundaries — the corruption class this must never cause
;; ============================================================================

(deftest token-boundaries-are-respected
  (let [s (sigma/prefix-sigma {"foo.bar" "Q"})]
    (testing "a longer symbol that merely STARTS with the prefix is untouched"
      (is (= "foo.barbaz" (sigma/rewrite-text s "foo.barbaz")))
      (is (= "foo.bar-quux" (sigma/rewrite-text s "foo.bar-quux")))
      (is (= "foo.barbaz foo.bar-quux Q.baz Q"
             (sigma/rewrite-text s "foo.barbaz foo.bar-quux foo.bar.baz foo.bar"))))
    (testing "a prefix interior to a longer token is untouched"
      (is (= "xfoo.bar" (sigma/rewrite-text s "xfoo.bar")))
      (is (= "a.foo.bar" (sigma/rewrite-text s "a.foo.bar"))))
    (testing "apply-sigma applies the same boundary rule to a bare name"
      (is (= "foo.barbaz" (sigma/apply-sigma s "foo.barbaz")))
      (is (= "Q.baz" (sigma/apply-sigma s "foo.bar.baz"))))))

(deftest rewrites-reader-forms-and-string-literals
  (let [s (sigma/prefix-sigma {"hive-carto.relocate" "hive-relocate"})]
    (testing "keyword namespaces"
      (is (= ":hive-relocate.core/kw"
             (sigma/rewrite-text s ":hive-carto.relocate.core/kw"))))
    (testing "quoted symbols and var-quotes"
      (is (= "(require 'hive-relocate.core.wave)"
             (sigma/rewrite-text s "(require 'hive-carto.relocate.core.wave)")))
      (is (= "#'hive-relocate.core.wave/f"
             (sigma/rewrite-text s "#'hive-carto.relocate.core.wave/f"))))
    (testing "a qualified name inside a string literal"
      (is (= "\"hive-relocate.core.sigma/apply-sigma\""
             (sigma/rewrite-text s "\"hive-carto.relocate.core.sigma/apply-sigma\""))))
    (testing "delimiters, EOL and EOF terminate a token"
      (is (= "[hive-relocate] (hive-relocate) {hive-relocate 1} hive-relocate,x hive-relocate\nEOL"
             (sigma/rewrite-text
              s "[hive-carto.relocate] (hive-carto.relocate) {hive-carto.relocate 1} hive-carto.relocate,x hive-carto.relocate\nEOL"))))
    (testing "near-misses stay put"
      (is (= "hive-carto.relocated hive-carto.relocate-extra"
             (sigma/rewrite-text s "hive-carto.relocated hive-carto.relocate-extra"))))))

;; ============================================================================
;; A to-prefix containing its own from-prefix — NOT idempotent, by construction
;; ============================================================================

(deftest growing-sigma-is-not-idempotent
  (testing "when the to-prefix contains the from-prefix, a second pass grows again"
    (let [s    (sigma/prefix-sigma {"foo" "foo.bar"})
          once (sigma/rewrite-text s "foo.core foo")]
      (is (= "foo.bar.core foo.bar" once))
      (is (= "foo.bar.bar.core foo.bar.bar" (sigma/rewrite-text s once))
          "rewrite-text must be applied EXACTLY once — idempotence is a property
           of the sigma (from-set disjoint from to-set), never of the pass"))))

;; ============================================================================
;; Degenerate inputs
;; ============================================================================

(deftest degenerate-inputs
  (testing "an empty sigma is the identity"
    (let [s (sigma/prefix-sigma {})]
      (is (= "a.b" (sigma/apply-sigma s "a.b")))
      (is (= "anything a.b" (sigma/rewrite-text s "anything a.b")))
      (is (m/validate schema/Sigma s))))
  (testing "blank from-prefixes are dropped at construction"
    (is (= [] (:sigma/prefix-map (sigma/prefix-sigma {"" "x"})))))
  (testing "empty text"
    (is (= "" (sigma/rewrite-text (sigma/prefix-sigma {"a" "b"}) ""))))
  (testing "a namespace outside the domain is returned unchanged"
    (is (= "other.ns" (sigma/apply-sigma (sigma/prefix-sigma {"a" "b"}) "other.ns")))))
