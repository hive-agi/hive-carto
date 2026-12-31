;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.sigma-test
  "Sigma is the load-bearing functor: its INVERTIBILITY is what turns
   verification into `post = sigma(pre)`. `sigma-roundtrip-is-identity` PROVES
   that property; the tables pin longest-prefix + token-boundary semantics."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.mutation :as mut]
            [hive-carto.relocate.core.sigma :as sigma]))

;; ---------------------------------------------------------------------------
;; PROVEN: invertibility
;; ---------------------------------------------------------------------------

(def ^:private seg-gen (gen/not-empty gen/string-alphanumeric))

;; A single-pair sigma over prefixes with disjoint first chars (`z…`/`q…`) can
;; never have one prefix be a boundary-prefix of the other, so the roundtrip is
;; identity for any qn built from the source prefix.
(defspec sigma-roundtrip-is-identity 300
  (prop/for-all [fseg seg-gen
                 tseg seg-gen
                 tail (gen/vector seg-gen 0 5)]
    (let [from (str "z" fseg)
          to   (str "q" tseg)
          s    (sigma/prefix-sigma {from to})
          x    (str/join "." (cons from tail))]
      (= x (sigma/apply-sigma (sigma/invert-sigma s)
                              (sigma/apply-sigma s x))))))

(defspec rewrite-text-roundtrip-is-identity 200
  (prop/for-all [fseg seg-gen
                 tseg seg-gen]
    (let [from (str "z" fseg)
          to   (str "q" tseg)
          s    (sigma/prefix-sigma {from to})
          text (str "(ns app (:require [" from ".foo :as f] [" from ".bar :as b]))")]
      (= text (sigma/rewrite-text (sigma/invert-sigma s)
                                  (sigma/rewrite-text s text))))))

;; ---------------------------------------------------------------------------
;; ENFORCED: the invertibility precondition
;; ---------------------------------------------------------------------------

(deftest prefix-sigma-refuses-a-non-invertible-sigma
  (testing "two pairs sharing a to-prefix make the inverse ambiguous, so the
            constructor refuses rather than handing out a sigma whose roundtrip
            silently loses a namespace"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not invertible"
                          (sigma/prefix-sigma {"alpha" "shared" "beta" "shared"})))
    (is (false? (sigma/invertible?
                 {:sigma/prefix-map [["alpha" "shared"] ["beta" "shared"]]})))))

(deftest nested-prefixes-consistent-remainder-are-invertible
  (testing "a longer from-prefix nested under a shorter one round-trips when the
            trailing segment is PRESERVED, so the hive-knowledge -> hive-carto
            shape with a matching sub-namespace is admitted"
    (let [n (sigma/prefix-sigma {"hive-knowledge"            "hive-carto"
                                 "hive-knowledge.structural" "hive-carto.structural"})]
      (is (true? (sigma/invertible? n)))
      (doseq [x ["hive-knowledge"
                 "hive-knowledge.scan"
                 "hive-knowledge.structural"
                 "hive-knowledge.structural.core"]]
        (is (= x (sigma/apply-sigma (sigma/invert-sigma n)
                                    (sigma/apply-sigma n x))))))))

(deftest nested-prefixes-changed-remainder-are-refused
  (testing "a nested pair that CHANGES the trailing segment is non-injective:
            hive-knowledge.artisan (short rule) and hive-knowledge.structural
            (long rule) both land on hive-carto.artisan, so the inverse loses the
            second source — the constructor must refuse it"
    (let [raw {:sigma/prefix-map [["hive-knowledge.structural" "hive-carto.artisan"]
                                  ["hive-knowledge" "hive-carto"]]}]
      (is (= "hive-carto.artisan" (sigma/apply-sigma raw "hive-knowledge.structural")))
      (is (= "hive-carto.artisan" (sigma/apply-sigma raw "hive-knowledge.artisan"))
          "the collision the old bare/.x probe missed")
      (is (false? (sigma/invertible? raw)))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not invertible"
                            (sigma/prefix-sigma {"hive-knowledge"            "hive-carto"
                                                 "hive-knowledge.structural" "hive-carto.artisan"}))))))

;; ---------------------------------------------------------------------------
;; longest-prefix + token-boundary tables
;; ---------------------------------------------------------------------------

;; A raw (unchecked) sigma — the different-remainder second pair is genuinely
;; non-invertible (see nested-prefixes-changed-remainder-are-refused), but
;; apply-sigma/rewrite-text need no invertibility, and that pair is what makes
;; longest-prefix-wins observable (a consistent-remainder pair would collapse to
;; the short rule's output).
(def ^:private s
  {:sigma/prefix-map [["hive-knowledge.structural" "hive-carto.artisan"]
                      ["hive-knowledge" "hive-carto"]]})

(deftest apply-sigma-boundary-and-longest
  (testing "longest matching prefix wins"
    (is (= "hive-carto.artisan.core" (sigma/apply-sigma s "hive-knowledge.structural.core"))))
  (testing "shorter prefix applies when the longer one does not hit"
    (is (= "hive-carto.foo.bar" (sigma/apply-sigma s "hive-knowledge.foo.bar"))))
  (testing "qualified name — slash is a boundary"
    (is (= "hive-carto.foo/baz" (sigma/apply-sigma s "hive-knowledge.foo/baz"))))
  (testing "exact prefix"
    (is (= "hive-carto" (sigma/apply-sigma s "hive-knowledge"))))
  (testing "NOT an interior/partial-token match"
    (is (= "hive-knowledgeable.foo" (sigma/apply-sigma s "hive-knowledgeable.foo"))))
  (testing "no matching prefix — passthrough"
    (is (= "clojure.core/inc" (sigma/apply-sigma s "clojure.core/inc")))))

(deftest rewrite-text-respects-token-boundaries
  (is (= "(ns x (:require [hive-carto.foo :as f] [hive-knowledgeable.zz :as z]))"
         (sigma/rewrite-text s "(ns x (:require [hive-knowledge.foo :as f] [hive-knowledgeable.zz :as z]))")))
  (testing "fully-qualified symbol in body"
    (is (= "hive-carto.artisan.core/extract-form"
           (sigma/rewrite-text s "hive-knowledge.structural.core/extract-form")))))

(deftest invert-sigma-swaps-pairs
  (let [inv (sigma/invert-sigma s)]
    (is (= "hive-knowledge.structural.x" (sigma/apply-sigma inv "hive-carto.artisan.x")))
    (is (= "hive-knowledge.y" (sigma/apply-sigma inv "hive-carto.y")))))

;; ---------------------------------------------------------------------------
;; hive-test hand mutants — apply-sigma has a scalar output, so schema mutation
;; has nothing to corrupt; these kill the plausible WRONG implementations.
;; ---------------------------------------------------------------------------

(mut/deftest-mutations apply-sigma-mutants-caught
  hive-carto.relocate.core.sigma/apply-sigma
  [["identity-passthrough" (fn [_ x] x)]
   ["ignores-token-boundary"
    (fn [{m :sigma/prefix-map} x]
      (or (some (fn [[f t]] (when (str/starts-with? x f) (str t (subs x (count f))))) m) x))]
   ["shortest-prefix-first"
    (fn [{m :sigma/prefix-map} x]
      (or (some (fn [[f t]]
                  (when (or (= x f)
                            (and (str/starts-with? x f)
                                 (#{\. \/} (nth x (count f) nil))))
                    (str t (subs x (count f)))))
                (sort-by (comp count first) m))
          x))]]
  (fn []
    (is (= "hive-carto.artisan.core" (sigma/apply-sigma s "hive-knowledge.structural.core")))
    (is (= "hive-knowledgeable.foo" (sigma/apply-sigma s "hive-knowledgeable.foo")))
    (is (= "hive-carto" (sigma/apply-sigma s "hive-knowledge")))))
