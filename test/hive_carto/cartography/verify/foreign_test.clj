(ns hive-carto.cartography.verify.foreign-test
  "A foreign declaration's obligation: its law id, admission of an ansatz
   artifact into the proof index, and the certificate it then earns. The
   handler leg is crossed over a stub tier so the :proof rung shows up in a
   `types` answer without any kernel."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.handlers.types :as h]
            [hive-carto.cartography.lang.ports :as lports]
            [hive-carto.cartography.types.candidate :as cand]
            [hive-carto.cartography.types.dialects.all :as all]
            [hive-carto.cartography.verify.foreign :as foreign]
            [hive-carto.cartography.verify.proofs :as proofs]
            [hive-carto.cartography.verify.vocabulary :as vocab]
            [hive-carto.artisan.carto.algebra.laws :as laws]))

;; =============================================================================
;; The law id, pure
;; =============================================================================

(deftest the-law-id-files-a-declaration-under-its-language
  (is (= :foreign/go.store.Add (proofs/foreign-law-id "go" "store/Add")))
  (is (= :foreign/zig.m.add (proofs/foreign-law-id "zig" "m/add"))))

(defspec the-law-id-is-a-qualified-keyword-for-any-spelling 100
  (prop/for-all [lang (gen/not-empty gen/string-alphanumeric)
                 qn   (gen/not-empty gen/string-alphanumeric)]
    (let [k (proofs/foreign-law-id lang qn)]
      (and (qualified-keyword? k)
           (= "foreign" (namespace k))
           (= k (proofs/foreign-law-id lang qn))))))

;; =============================================================================
;; Admission and the certificate
;; =============================================================================

(def the-ref
  {:law-id   (proofs/foreign-law-id "stub" "m/add")
   :theorem  'add-right-id
   :artifact "sha256:0000000000000000000000000000000000000000000000000000000000000000"
   :prover   :ansatz})

(defn- forget-admission!
  "Undo `foreign/admit!` both ways: the artifact out of the proof index and
   the obligation out of the law registry, so a warm image keeps neither."
  []
  (proofs/forget! (:law-id the-ref))
  (laws/deregister-obligation! (:law-id the-ref)))

(deftest an-admitted-artifact-certifies-the-declaration-at-proof
  (try
    (foreign/admit! the-ref)
    (let [c (foreign/certificate "stub" "m/add")]
      (is (= :proof (:tier c)))
      (is (= :proven (:verdict c)))
      (is (= #{"m/add"} (:anchors c))))
    (finally (forget-admission!)))
  (testing "with the artifact forgotten the same obligation stands at :none"
    (let [c (foreign/certificate "stub" "m/add")]
      (is (= :none (:tier c)))
      (is (= :unknown (:verdict c))))))

(deftest a-candidate-carries-the-artifact-that-discharges-its-law
  (let [c {:qn "m/add" :lang "stub" :contract {}}]
    (is (= the-ref (:proof (cand/with-proof c {(:law-id the-ref) the-ref}))))
    (is (nil? (:proof (cand/with-proof c {}))))
    (is (nil? (cand/with-proof nil {(:law-id the-ref) the-ref})))))

;; =============================================================================
;; The handler leg, over a stub tier
;; =============================================================================

(defrecord StubTier []
  lports/ILangDialect
  (language [_] :stub)
  (claims-extension? [_ ext] (= "stub" ext))
  lports/ILangParse
  (parse-source [_ _] {:decls [{:name "add" :line 1} {:name "greet" :line 5}]})
  lports/ILangEvidence
  (contract-of [_ d]
    (when (= "add" (:name d))
      {:schema [:=> [:cat :int :int] :int] :unmapped [] :arity 2}))
  (provable-of [_ d] {:provable? (= "add" (:name d)) :reasons [] :details []})
  (lift-of [_ _] {:error "not needed here" :reason :entry-absent}))

(defn- types-answer []
  (all/install!)
  (let [rows [{:qn "m/add" :file "/r/m.stub" :type "function" :line 1}]]
    (json/read-str
     (:text (h/handle-types* (fn [_] rows)
                             (fn [_] "text the stub never reads")
                             vocab/ladder-order
                             (fn [p] (when (str/ends-with? p ".stub") (->StubTier)))
                             {:source "source"}))
     :key-fn keyword)))

(deftest the-types-answer-shows-the-proof-rung-for-an-admitted-foreign-function
  (try
    (foreign/admit! the-ref)
    (let [answer (types-answer)]
      (is (= {:proof 1} (:by-tier answer)))
      (is (= "proof" (get-in answer [:ladder :highest]))))
    (finally (forget-admission!)))
  (testing "and the malli rung once the artifact is forgotten"
    (let [answer (types-answer)]
      (is (= {:malli 1} (:by-tier answer)))
      (is (= "malli" (get-in answer [:ladder :highest]))))))
