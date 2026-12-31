;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.datalog-multi-trifecta-test
  "Trifecta tests for `handle-multi-datalog` (U1.2 — named bag of Datalog
   queries over the KG store).

   - Unit:     map and vector input normalisation; per-query :inputs/:as-of/
               :limit override semantics; mutating-syntax rejection isolated
               to one entry; bad-EDN isolated to one entry; missing :queries
               error.
   - Property: for any random map of N valid+invalid query specs, total =
               success + failed and both counters match the per-result
               breakdown; per-query failures never abort the bag.
   - Golden:   pinned response shape for a 3-query bag against a stub KG
               slot query — verifies the public envelope (success/total/
               success-count/failed-count/results) is stable.

   The tests bind the handler's KG-slot resolve seam to a deterministic
   in-memory query fn, so no live KG store is required."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.handlers.datalog :as dl]
            [hive-carto.runtime.ports :as ports]))

;; =============================================================================
;; Test helpers — deterministic stub KG
;; =============================================================================

(defn- stub-query
  "Deterministic stand-in for the KG slot query fn `(slot q & inputs)`.
   Always returns three one-element tuples."
  [_slot _q & _inputs]
  [[1] [2] [3]])

(defn- text->edn [r]
  (let [t (or (:text r) "")]
    (try
      (json/read-str t :key-fn keyword)
      (catch Exception _
        (try (read-string t) (catch Exception _ {:raw t}))))))

(defn- with-stub-kg
  "Call `f` with `qfn` (default `stub-query`) installed as the KG slot store.

   Installs a PORT rather than redefining a resolve seam by symbol: the
   handler reaches its store through `cartography.slots`, which prefers an
   installed port, so this substitutes the store the way any embedder would.
   Stubbing by symbol name silently stopped intercepting the moment the host
   reference moved behind the seam."
  ([f] (with-stub-kg stub-query f))
  ([qfn f]
   (ports/with-ports {:kg/slot-query qfn} (f))))

;; =============================================================================
;; Unit
;; =============================================================================

(deftest unit-missing-queries-errors
  (testing "no :queries → error envelope with isError"
    (let [r (dl/handle-multi-datalog {})]
      (is (true? (:isError r)))
      (is (string? (:text r)))
      (is (str/includes? (:text r) "queries is required")))))

(deftest unit-empty-queries-errors
  (testing "empty map and empty vector both error"
    (let [r1 (dl/handle-multi-datalog {:queries {}})
          r2 (dl/handle-multi-datalog {:queries []})]
      (is (true? (:isError r1)))
      (is (true? (:isError r2))))))

(deftest unit-map-form-success
  (with-stub-kg
    (fn []
      (testing "map of name->edn-string runs all queries"
        (let [r   (dl/handle-multi-datalog
                   {:queries {:a "[:find ?e :where [?e :foo/bar]]"
                              :b "[:find ?e :where [?e :baz/qux]]"}})
              edn (text->edn r)]
          (is (false? (boolean (:isError r))))
          (is (true? (:success edn)))
          (is (= 2 (:total-queries edn)))
          (is (= 2 (:success-count edn)))
          (is (= 0 (:failed-count edn)))
          (is (= #{:a :b} (-> edn :results keys set)))
          (is (true? (-> edn :results :a :success)))
          (is (= 3 (-> edn :results :a :result-count))))))))

(deftest unit-vector-form-with-names
  (with-stub-kg
    (fn []
      (testing "vector of {:name :datalog} specs is accepted"
        (let [r (dl/handle-multi-datalog
                 {:queries [{:name "first"  :datalog "[:find ?e :where [?e :a]]"}
                            {:name "second" :datalog "[:find ?e :where [?e :b]]"}]})
              edn (text->edn r)]
          (is (true? (:success edn)))
          (is (= #{:first :second} (-> edn :results keys set))))))))

(deftest unit-vector-form-without-names-autonames
  (with-stub-kg
    (fn []
      (testing "vector entries without :name get q0/q1/... ids"
        (let [r   (dl/handle-multi-datalog
                   {:queries ["[:find ?e :where [?e :a]]"
                              "[:find ?e :where [?e :b]]"]})
              edn (text->edn r)]
          (is (= #{:q0 :q1} (-> edn :results keys set))))))))

(deftest unit-mutating-isolated-to-one-entry
  (with-stub-kg
    (fn []
      (testing "one mutating clause fails only that entry; rest succeed"
        (let [r   (dl/handle-multi-datalog
                   {:queries {:good "[:find ?e :where [?e :a]]"
                              :bad  "[:find ?e :where [?e :a] [:db/add 1 :foo 2]]"}})
              edn (text->edn r)]
          (is (true? (:success edn)))
          (is (= 1 (:success-count edn)))
          (is (= 1 (:failed-count edn)))
          (is (true? (-> edn :results :good :success)))
          (is (false? (-> edn :results :bad :success)))
          (is (str/includes? (-> edn :results :bad :error) "Read-only")))))))

(deftest unit-bad-edn-isolated
  (with-stub-kg
    (fn []
      (testing "EDN parse error in one entry doesn't kill the others"
        (let [r   (dl/handle-multi-datalog
                   {:queries {:good   "[:find ?e :where [?e :a]]"
                              :broken "[:find ?e :where ["}})
              edn (text->edn r)]
          (is (true? (:success edn)))
          (is (= 1 (:success-count edn)))
          (is (= 1 (:failed-count edn)))
          (is (str/includes? (-> edn :results :broken :error) "EDN parse")))))))

(deftest unit-per-query-limit-overrides-default
  (let [bigger (fn [_slot _q & _ins] (mapv vector (range 1 11)))]
    (with-stub-kg bigger
      (fn []
        (testing "per-spec :limit shrinks results below top-level default"
          (let [r   (dl/handle-multi-datalog
                     {:limit   100
                      :queries {:capped {:datalog "[:find ?e :where [?e :a]]"
                                         :limit   1}}})
                edn (text->edn r)]
            (is (= 10 (-> edn :results :capped :result-count)))
            (is (= 1 (count (-> edn :results :capped :results))))
            (is (true? (-> edn :results :capped :truncated)))))))))

;; =============================================================================
;; Property — disjoint cover invariant: total = success + failed
;; =============================================================================

(def ^:private valid-q   "[:find ?e :where [?e :ok]]")
(def ^:private mutating-q "[:find ?e :where [?e :a] [:db/add 1 :foo 2]]")
(def ^:private broken-q  "[:find ?e :where [")

(def ^:private one-spec
  (gen/elements [valid-q mutating-q broken-q]))

(def ^:private bag-gen
  (gen/let [n   (gen/choose 1 6)
            vs  (gen/vector one-spec n)]
    (into {} (map-indexed (fn [i v] [(keyword (str "k" i)) v]) vs))))

(tc/defspec multi-datalog-counts-cover 50
  (prop/for-all [bag bag-gen]
    (let [r    (with-stub-kg #(dl/handle-multi-datalog {:queries bag}))
          edn  (text->edn r)
          n    (count bag)]
      (and (= n   (:total-queries edn))
           (= n   (+ (:success-count edn) (:failed-count edn)))
           (= (:success-count edn)
              (count (filter (comp :success val) (:results edn))))
           (= (:failed-count edn)
              (count (filter (comp not :success val) (:results edn))))))))

;; =============================================================================
;; Golden — pinned response shape for a 3-query bag
;; =============================================================================

(deftest golden-shape-stable
  (with-stub-kg
    (fn []
      (testing "envelope keys + per-query keys match the public contract"
        (let [r   (dl/handle-multi-datalog
                   {:queries {:a valid-q
                              :b valid-q
                              :c mutating-q}})
              edn (text->edn r)]
          (is (= #{:success :total-queries :success-count :failed-count :results}
                 (set (keys edn))))
          (is (= 3 (:total-queries edn)))
          (is (= 2 (:success-count edn)))
          (is (= 1 (:failed-count edn)))
          ;; Successful entries carry the documented keys
          (is (= #{:success :query :slot :as-of :result-count :truncated :results}
                 (set (keys (-> edn :results :a)))))
          ;; Failed entries carry success+error
          (is (= #{:success :error}
                 (set (keys (-> edn :results :c))))))))))
