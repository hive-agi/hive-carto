;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.property-inference-test
  "U3.3 property-inference tests.

   Two layers:
     - Per-rule deftest unit checks (one rule, one expected confidence
       branch). Cheap, focused, document each rule's truth table.
     - `(deftrifecta infer-properties …)` for the integration surface
       (`pi/infer-properties`) — golden snapshot + generative property +
       mutation tests in one form, per `feedback_hive_test_trifecta`."
  (:require
   [clojure.test :refer [deftest is testing]]
   [clojure.test.check.generators :as gen]
   [hive-dsl.result :as r]
   [hive-test.trifecta :refer [deftrifecta]]
   [hive-carto.carto-editing.property-inference :as pi]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def shape-row-pure-leaf
  {:qn "demo/identity-fn"
   :sigs #{"defn" "fn" "fn-leaf" "fn-arity-1" "vis-public" "no-doc"}})

(def shape-row-result-fn
  {:qn "demo/parse-int"
   :sigs #{"defn" "fn" "fn-arity-1" "fn-returning-Result" "vis-public" "has-doc"}})

(def shape-row-map-builder
  {:qn "demo/build-config"
   :sigs #{"defn" "fn" "fn-arity-2" "map-builder-fn" "vis-public" "has-doc"}})

(def purity-row-clean
  {:qn "demo/identity-fn" :effect-set #{}})

(def purity-row-effectful
  {:qn "demo/save-config" :effect-set #{:io :state}})

(def runtime-row-result
  {:qn "demo/parse-int"
   :calls 1000 :errors 2
   :arg-shapes    #{[:string]}
   :return-shapes #{:Result}
   :confidence    0.9})

(def runtime-row-uniform-args
  {:qn "demo/lookup"
   :calls 500 :errors 0
   :arg-shapes    #{[:keyword :map]}
   :return-shapes #{:string}
   :confidence    0.85})

(def runtime-row-conflict-result
  {:qn "demo/parse-int"
   :calls 100 :errors 0
   :arg-shapes    #{[:string]}
   :return-shapes #{:nil :string}
   :confidence    0.7})

;; =============================================================================
;; Per-rule unit tests
;; =============================================================================

(deftest rule-result-return-corroborated
  (testing "static fn-returning-Result + dyn :Result → CORROBORATED-CAP"
    (let [p (pi/rule-result-return {:sigs    (:sigs shape-row-result-fn)
                                    :runtime runtime-row-result})]
      (is (some? p))
      (is (= :result-return (:rule p)))
      (is (= pi/CORROBORATED-CAP (:confidence p)))
      (is (= [:=> [:cat]
              [:or
               [:tuple [:= :ok] :any]
               [:tuple [:= :err] :any]]]
             (:proposed-spec p))))))

(deftest rule-result-return-static-only
  (testing "static fn-returning-Result, no runtime → STATIC-ONLY-CAP"
    (let [p (pi/rule-result-return {:sigs (:sigs shape-row-result-fn)
                                    :runtime nil})]
      (is (= pi/STATIC-ONLY-CAP (:confidence p))))))

(deftest rule-result-return-runtime-only
  (testing "no static signal, runtime sees :Result → RUNTIME-ONLY-CAP"
    (let [p (pi/rule-result-return {:sigs    #{"defn" "fn"}
                                    :runtime {:return-shapes #{:Result}}})]
      (is (= pi/RUNTIME-ONLY-CAP (:confidence p))))))

(deftest rule-result-return-conflict
  (testing "static says Result, runtime never sees one → CONFLICT-CONFIDENCE"
    (let [p (pi/rule-result-return {:sigs    (:sigs shape-row-result-fn)
                                    :runtime runtime-row-conflict-result})]
      (is (= pi/CONFLICT-CONFIDENCE (:confidence p))))))

(deftest rule-result-return-no-signal
  (testing "no static, no dyn → nil"
    (is (nil? (pi/rule-result-return {:sigs #{} :runtime nil})))))

(deftest rule-pure-leaf-fires
  (testing "fn-leaf + empty effect-set → :pure metadata"
    (let [p (pi/rule-pure-leaf {:sigs   (:sigs shape-row-pure-leaf)
                                :purity purity-row-clean})]
      (is (some? p))
      (is (= :pure-leaf (:rule p)))
      (is (= {:pure true} (:proposed-meta p))))))

(deftest rule-pure-leaf-skips-effectful
  (testing "fn-leaf + non-empty effect-set → no proposal"
    (is (nil? (pi/rule-pure-leaf
               {:sigs   (:sigs shape-row-pure-leaf)
                :purity {:effect-set #{:io}}})))))

(deftest rule-pure-leaf-skips-non-leaf
  (testing "no fn-leaf sig → no proposal"
    (is (nil? (pi/rule-pure-leaf
               {:sigs #{"defn" "fn"} :purity {:effect-set #{}}})))))

(deftest rule-effects-fires-with-effect-set
  (testing "non-empty :effect-set → :effects metadata"
    (let [p (pi/rule-effects {:purity purity-row-effectful})]
      (is (some? p))
      (is (= :effects (:rule p)))
      (is (= #{:io :state} (-> p :proposed-meta :effects))))))

(deftest rule-effects-skips-pure
  (testing "empty :effect-set → no proposal"
    (is (nil? (pi/rule-effects {:purity purity-row-clean})))))

(deftest rule-map-builder-corroborated
  (testing "map-builder-fn + runtime :map → CORROBORATED-CAP"
    (let [p (pi/rule-map-builder
             {:sigs    (:sigs shape-row-map-builder)
              :runtime {:return-shapes #{:map}}})]
      (is (= pi/CORROBORATED-CAP (:confidence p)))
      (is (= [:=> [:cat] :map] (:proposed-spec p))))))

(deftest rule-map-builder-conflict
  (testing "static map-builder-fn but runtime never returns :map → CONFLICT"
    (let [p (pi/rule-map-builder
             {:sigs    (:sigs shape-row-map-builder)
              :runtime {:return-shapes #{:nil :string}}})]
      (is (= pi/CONFLICT-CONFIDENCE (:confidence p))))))

(deftest rule-arg-shapes-uniform
  (testing "uniform per-position arg shapes → typed input spec"
    (let [p (pi/rule-arg-shapes {:runtime runtime-row-uniform-args})]
      (is (some? p))
      (is (= [:=> [:cat :keyword :map] :any] (:proposed-spec p)))
      (is (= pi/RUNTIME-ONLY-CAP (:confidence p))))))

(deftest rule-arg-shapes-mixed
  (testing "mixed per-position shapes → no proposal"
    (is (nil? (pi/rule-arg-shapes
               {:runtime {:arg-shapes #{[:keyword :map]
                                        [:string :map]}}})))))

(deftest rule-arg-shapes-mixed-arity
  (testing "differing arities → no proposal"
    (is (nil? (pi/rule-arg-shapes
               {:runtime {:arg-shapes #{[:keyword :map]
                                        [:keyword]}}})))))

;; =============================================================================
;; Trifecta — integration over pi/infer-properties
;; =============================================================================
;;
;; Golden cases freeze canonical input → output snapshots. Property
;; facet asserts the universal invariants (:confidence ∈ [0, 0.95];
;; output sorted by confidence desc; ROK never throws). Mutation
;; facet ships three broken impls; the property predicate must
;; reject each one.

(def gen-shape-tag
  (gen/elements [:keyword :map :Result :string :nil :seq :vector :symbol :other]))

(def gen-arg-vec (gen/vector gen-shape-tag 1 4))

(def gen-runtime-row
  (gen/let [qn  (gen/elements ["demo/parse-int" "demo/build-config" "demo/lookup"])
            cn  (gen/large-integer* {:min 1 :max 1000000})
            en  (gen/large-integer* {:min 0 :max 100})
            rs  (gen/set gen-shape-tag {:min-elements 0 :max-elements 4})
            avs (gen/set gen-arg-vec {:min-elements 0 :max-elements 4})]
    {:qn qn :calls cn :errors en :return-shapes rs :arg-shapes avs}))

(def gen-input
  (gen/let [runtime-rows (gen/vector gen-runtime-row 0 4)]
    {:shape-rows  [shape-row-result-fn shape-row-map-builder shape-row-pure-leaf]
     :purity-rows [purity-row-clean purity-row-effectful]
     :runtime-rows runtime-rows}))

(defn well-shaped?
  "Universal invariants for `pi/infer-properties` output. Returns true
   when output is ROK, every confidence is in [0, CORROBORATED-CAP],
   and proposals are sorted by confidence descending."
  [out]
  (and (r/ok? out)
       (let [props (:ok out)
             confs (mapv :confidence props)]
         (and (every? (fn [c] (and (number? c)
                                   (>= c 0.0)
                                   (<= c pi/CORROBORATED-CAP)))
                      confs)
              (= confs (vec (sort > confs)))))))

(deftrifecta infer-properties-trifecta
  pi/infer-properties
  {;; Golden facet — canonical input → ROK proposal vec snapshot.
   :golden-path "test/golden/property_inference.edn"
   :cases       {:empty            {}
                 :result-only      {:shape-rows [shape-row-result-fn]}
                 :result-corrob    {:shape-rows   [shape-row-result-fn]
                                    :runtime-rows [runtime-row-result]}
                 :result-conflict  {:shape-rows   [shape-row-result-fn]
                                    :runtime-rows [runtime-row-conflict-result]
                                    :rules        [#'pi/rule-result-return]
                                    :min-confidence 0.50}
                 :map-builder      {:shape-rows   [shape-row-map-builder]
                                    :runtime-rows [{:qn "demo/build-config"
                                                    :return-shapes #{:map}}]}
                 :pure-leaf-meta   {:shape-rows  [shape-row-pure-leaf]
                                    :purity-rows [purity-row-clean]}
                 :effectful-meta   {:purity-rows [purity-row-effectful]}}
   :xf          (fn [out]
                  (when (r/ok? out)
                    (mapv #(select-keys % [:qn :rule :confidence
                                           :proposed-spec :proposed-meta])
                          (:ok out))))

   ;; Property facet — random shape/purity/runtime rows; output must
   ;; be well-shaped (sorted desc, confidence-bounded, ROK).
   :gen         gen-input
   :pred        well-shaped?
   :num-tests   100

   ;; Mutation facet — three broken impls; well-shaped? must reject each.
   :mutations
   [["always-empty"
     (fn [_] (r/ok []))]
    ["confidence-out-of-bound"
     (fn [opts]
       (let [base (pi/infer-properties opts)]
         (if (r/ok? base)
           (r/ok (mapv #(assoc % :confidence 1.5) (:ok base)))
           base)))]
    ["sort-asc-instead-of-desc"
     (fn [opts]
       (let [base (pi/infer-properties opts)]
         (if (r/ok? base)
           (r/ok (vec (sort-by :confidence (:ok base))))
           base)))]]})

;; =============================================================================
;; Helper-fn unit tests
;; =============================================================================

(deftest proposals-by-qn-groups
  (let [proposals [{:qn "a/x" :rule :r1}
                   {:qn "a/x" :rule :r2}
                   {:qn "b/y" :rule :r1}]
        grouped   (pi/proposals-by-qn proposals)]
    (is (= 2 (count (get grouped "a/x"))))
    (is (= 1 (count (get grouped "b/y"))))))

(deftest highest-confidence-per-qn-picks-max
  (let [proposals [{:qn "a/x" :confidence 0.5 :rule :r1}
                   {:qn "a/x" :confidence 0.9 :rule :r2}
                   {:qn "b/y" :confidence 0.7 :rule :r1}]
        best      (pi/highest-confidence-per-qn proposals)]
    (is (= :r2 (-> best (get "a/x") :rule)))
    (is (= :r1 (-> best (get "b/y") :rule)))))

(deftest infer-properties-error-handling
  (testing "rule that throws is silently skipped, others still run"
    (let [throwing-rule (fn [_ctx] (throw (ex-info "bad rule" {})))
          res (pi/infer-properties
               {:shape-rows  [shape-row-result-fn]
                :runtime-rows [runtime-row-result]
                :rules       [throwing-rule #'pi/rule-result-return]})]
      (is (r/ok? res))
      (is (= 1 (count (:ok res)))))))
