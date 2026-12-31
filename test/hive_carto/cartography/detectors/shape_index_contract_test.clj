;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.shape-index-contract-test
  "Contract-driven facets for the Universal Shape Index, read back from its
   own `m/=>` contracts through `contract-io`.

   `Form` generates from a pool of def shapes (single / multi / variadic /
   docstring / attr-map defns, defs, protocols, records, Result tails,
   literals), so every classifier meets each branch it decides on.
   `shape-index-test` keeps the hand-written examples and properties."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.detectors.shape-index :as si]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: parse-form-shape agrees with each single-facet classifier.
(hst/deftrifecta-from-schema parse-form-shape-agrees-with-classifiers
  si/parse-form-shape
  {:in  (cio/in #'si/parse-form-shape)
   :out (cio/out #'si/parse-form-shape)
   :rel (fn [[form] out]
          (and (= (:form-type-sig out) (si/form-type-sig form))
               (= (:private? out) (si/private-defn? form))
               (= (:has-doc? out) (si/has-docstring? form))
               (= (:tail-class out) (some-> (si/body-tail form) si/classify-tail))))
   :golden-path "test/golden/carto/shape-index-parse-form-shape.edn"
   :n-cases 8
   :num-tests 300})

;; THEOREM: shape-sigs-of always carries exactly one visibility and one doc
;; sig, the form-type sig when there is one, and fn-leaf exactly for a fn
;; with no callees.
(hst/deftrifecta-from-schema sigs-carry-the-floor
  si/shape-sigs-of
  {:in  (cio/in #'si/shape-sigs-of)
   :out (cio/out #'si/shape-sigs-of)
   :rel (fn [[{:keys [shape callee-count] :or {callee-count 0}}] out]
          (and (= 1 (count (filter #{"vis-public" "vis-private"} out)))
               (= 1 (count (filter #{"has-doc" "no-doc"} out)))
               (or (nil? (:form-type-sig shape)) (contains? out (:form-type-sig shape)))
               (= (contains? out "fn-leaf")
                  (boolean (and (#{"defn" "defmacro"} (:form-type shape)) (zero? callee-count))))))
   :num-tests 300})

;; THEOREM: index-from-rows is a bijective inversion over the rows that carry
;; a string qn and some sigs.
(hst/deftrifecta-from-schema index-is-a-bijective-inversion
  si/index-from-rows
  {:in  (cio/in #'si/index-from-rows)
   :out (cio/out #'si/index-from-rows)
   :rel (fn [[rows] {:keys [by-sig by-qn]}]
          (let [pairs (set (for [{:keys [qn sigs]} rows :when (seq sigs), s sigs] [qn s]))]
            (and (= pairs (set (for [[qn ss] by-qn, s ss] [qn s])))
                 (= pairs (set (for [[s qns] by-sig, qn qns] [qn s]))))))
   :golden-path "test/golden/carto/shape-index-index-from-rows.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: classify-tail sends every literal and call to its class.
(hst/deftrifecta-from-schema classify-tail-by-literal
  si/classify-tail
  {:in  [:cat si/Form]
   :out (cio/out #'si/classify-tail)
   :rel (fn [[t] out]
          (cond (nil? t) (= :nil out) (keyword? t) (= :keyword out) (map? t) (= :map-builder out)
                (vector? t) (= :vector-builder out) (set? t) (= :set-builder out)
                (seq? t) (not (contains? #{:nil :keyword :map-builder :vector-builder :set-builder} out))
                :else (= :other out)))
   :golden-path "test/golden/carto/shape-index-classify-tail.edn"
   :n-cases 8
   :num-tests 300})

(deftest arities-and-counts
  (is (= #{2} (si/defn-arities '(defn f [a b] a))))
  (is (= #{1 2} (si/defn-arities '(defn f ([a] a) ([a b] b)))))
  (is (= #{:variadic} (si/defn-arities '(defn f [a & r] a))))
  (is (= :variadic (si/argv-arity '[a & b])))
  (is (nil? (si/argv-arity '(a))))
  (is (= 2 (si/protocol-method-count '(defprotocol P (a [this]) (b [this x])))))
  (is (= '[P Q] (si/defrecord-protocol-syms '(defrecord R [a] P (p [_] 1) Q (q [_] 2) P))))
  (is (nil? (si/body-tail '(def solo)))))

(deftest index-stats-and-scope-guards
  (is (= {:by-sig {"fn" #{"a/b"}} :by-qn {"a/b" #{"fn"}} :nodes 1 :sigs 1}
         (si/index-stats (si/index-from-rows [{:qn "a/b" :sigs #{"fn"}}]))))
  (is (= {:by-sig {} :by-qn {} :nodes 0 :sigs 0} (si/build-shape-index {:scope "  "})))
  (is (= [] (si/run-fn {:scope nil})))
  (is (nil? (si/clear-cache!)))
  (is (nil? (si/clear-cache! "x"))))

(deftest-contract-coverage every-shape-index-fn-is-contracted
  {:paths  ["src/hive_carto/cartography/detectors/shape_index.clj"]
   :exempt {}})
