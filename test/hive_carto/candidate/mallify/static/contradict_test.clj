;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.contradict-test
  "Refutation, and the far larger set of things that must NOT be refuted.

   A detector that reports a contract as wrong is only useful if silence means
   something. Most of this suite is about silence: every shape the lattice
   cannot decide has to abstain, because `admits-all?` answers false for
   anything it cannot read and every one of those would otherwise read as a bug."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.mallify.static.contradict :as cx]
            [hive-carto.candidate.mallify.static.facts :as facts]
            [hive-carto.candidate.mallify.static.rules :as rules]
            [hive-carto.cartography.source-forms :as source-forms]))

(defn- findings
  [src]
  (:findings (cx/check (facts/facts 'demo (source-forms/read-forms src)))))

(defn- kinds
  [src]
  (set (map :contradiction/kind (findings src))))

(defn- of-kind
  [src kind]
  (first (filter #(= kind (:contradiction/kind %)) (findings src))))

(deftest a-literal-return-refutes-a-declared-return-that-rejects-it
  (let [src "(ns demo (:require [malli.core :as m]))
             (defn verdict [o] (if (:ok? o) :applied :late))
             (m/=> verdict [:=> [:cat :any] [:enum :applied]])"
        f   (of-kind src :contradiction/return)]
    (is (some? f) "a tail returning :late refutes [:enum :applied]")
    (is (= 'demo/verdict (:contradiction/qn f)))
    (is (= [:enum :late] (:contradiction/returns f)))
    (is (= [:enum :applied] (:contradiction/declared f)))
    (testing "the row carries the facts that witnessed it"
      (is (= #{:fn/returns-literal :fn/contract}
             (set (map first (:contradiction/premises f))))))))

(deftest an-arg-vector-refutes-a-declared-cat-of-another-length
  (let [f (of-kind "(ns demo (:require [malli.core :as m]))
                    (defn tally [a b] (+ a b))
                    (m/=> tally [:=> [:cat :int] :int])"
                   :contradiction/arity)]
    (is (some? f))
    (is (= 2 (:contradiction/defined f)))
    (is (= 1 (:contradiction/declared f)))))

(deftest a-type-hint-refutes-a-declared-argument-that-rejects-it
  (let [f (of-kind "(ns demo (:require [malli.core :as m]))
                    (defn label [^String s] s)
                    (m/=> label [:=> [:cat :int] :string])"
                   :contradiction/hint)]
    (is (some? f))
    (is (= 0 (:contradiction/param f)))
    (is (= :string (:contradiction/hinted f)))
    (is (= :int (:contradiction/declared f)))))

;; ---------------------------------------------------------------------------
;; Silence. Each of these fired before the decidability gate existed.
;; ---------------------------------------------------------------------------

(deftest an-unresolvable-declared-schema-abstains
  (testing "a symbol names a schema var this pass cannot resolve"
    (is (empty? (kinds "(ns demo (:require [malli.core :as m]))
                        (defn build [x] {:a x})
                        (m/=> build [:=> [:cat :any] Target])"))))
  (testing "a form builds its schema at load time"
    (is (empty? (kinds "(ns demo (:require [malli.core :as m]))
                        (defn kind-of [x] :static)
                        (m/=> kind-of [:=> [:cat :any] (into [:enum] (sort kinds))])")))))

(deftest a-maybe-admits-nil-rather-than-being-refuted-by-it
  (is (empty? (kinds "(ns demo (:require [malli.core :as m]))
                      (defn lookup [x] (if x \"hit\" nil))
                      (m/=> lookup [:=> [:cat :any] [:maybe :string]])"))))

(deftest a-coarse-collection-literal-refutes-nothing
  (testing "literal-schema discards element structure, so :map cannot refute a structured map"
    (is (empty? (kinds "(ns demo (:require [malli.core :as m]))
                        (defn mk [x] {:a x})
                        (m/=> mk [:=> [:cat :any] [:map [:a :int]]])")))))

(deftest a-variadic-defn-yields-no-arity-finding
  (testing "[& xs] counts the & itself, so it must not read as a fixed arity"
    (let [src "(ns demo (:require [malli.core :as m]))
               (defn joiner [& parts] (apply str parts))
               (m/=> joiner [:=> [:cat :any] :string])"]
      (is (not (contains? (kinds src) :contradiction/arity)))
      (testing "and the fact that says so is projected"
        (is (contains? (facts/facts 'demo (source-forms/read-forms src))
                       [:fn/variadic 'demo/joiner]))))))

(deftest a-multi-arity-defn-yields-no-arity-finding
  (is (not (contains? (kinds "(ns demo (:require [malli.core :as m]))
                              (defn sized ([a] (sized a 0)) ([a b] [a b]))
                              (m/=> sized [:=> [:cat :any] :vector])")
                      :contradiction/arity))))

(deftest a-contract-the-code-agrees-with-is-silent
  (is (empty? (kinds "(ns demo (:require [malli.core :as m]))
                      (defn verdict [o] (if (:ok? o) :applied :late))
                      (m/=> verdict [:=> [:cat :any] [:enum :applied :late]])"))))

;; ---------------------------------------------------------------------------
;; The generator must not claim a fixed arity for a variadic function.
;; ---------------------------------------------------------------------------

(deftest sound-inference-abstains-on-a-variadic-function
  (testing ":fn/def counts the & , so assembling would widen the arity by one"
    (let [fs (facts/facts 'demo (source-forms/read-forms
                                 "(ns demo)
                                  (defn joiner [& parts] :joined)"))]
      (is (contains? fs [:fn/variadic 'demo/joiner]))
      (is (nil? (get (:contracts (rules/infer rules/sound-rules fs)) 'demo/joiner))))))
