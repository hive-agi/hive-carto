(ns hive-carto.cartography.verify.functor-law-test
  "THE theorem that makes composites free.

   certify : Patch -> Certificate is a MONOID HOMOMORPHISM from the patch monoid
   (concat-patch, empty-patch) to the certificate monoid (compose,
   identity-certificate):

     certify(concat A B) = compose(certify A, certify B)
     certify(empty-patch) = identity-certificate

   Prove the atoms once and every composed pipeline inherits its witness. These
   properties are the gate: if they fail, a composite's certificate is a lie."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.verify.schema :as vschema]
            [hive-carto.cartography.verify.certificate :as cert]
            [hive-carto.cartography.verify.producer :as prod]))

;; ---------------------------------------------------------------------------
;; Generators: leaf patches, and an evidence bundle per leaf spanning EVERY
;; witness shape — ladder-proven, law-proven, refuted, and no-evidence.
;; ---------------------------------------------------------------------------

(def gen-qn
  (gen/fmap (fn [[n s]] (str "ns" n "/fn" s))
            (gen/tuple (gen/choose 0 5) (gen/choose 0 5))))

(def gen-leaf
  (gen/one-of
   [(gen/fmap #(patch/carto-patch :patch/replace-form {:qn % :new-body "(defn f [] 1)"}) gen-qn)
    (gen/fmap #(patch/carto-patch :patch/delete-form {:qn %}) gen-qn)
    (gen/fmap #(patch/carto-patch :patch/add-require {:file (str "/" % ".clj") :ns "some.ns" :as nil})
              (gen/choose 0 3))]))

(def gen-patch
  "Random concat TREES — nested, not just flat pairs, so associativity and
   flattening are exercised."
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of [inner
                  (gen/fmap #(apply patch/concat-patch %) (gen/vector inner 0 3))]))
   (gen/one-of [gen-leaf (gen/return patch/empty-patch)])))

(def cancel-law :cancellation/add-remove-require)

(def gen-evidence
  (gen/elements
   [{}                                                              ; no evidence
    {:iso {:ok {:isomorphic? true}}}                                ; ladder :structural
    {:iso {:ok {:isomorphic? true}} :types {:ok {:emitted 1}}}      ; ladder :malli
    {:iso {:ok {:isomorphic? false}}}                               ; REFUTED
    {:iso {:error :iso/not-isomorphic}}                             ; refuted (error)
    {:obligations #{cancel-law}}                                    ; law, :generative
    {:iso {:ok {:isomorphic? true}}
     :obligations #{cancel-law}
     :proofs {cancel-law "fressian://deadbeef"}}]))                 ; law, :proof (ansatz)

(defn evidence-fn
  "Deterministic leaf -> evidence, so certify is a FUNCTION of the patch."
  [evidences]
  (fn [leaf]
    (nth evidences (mod (hash leaf) (count evidences)))))

(def gen-evidence-fn
  (gen/fmap evidence-fn (gen/not-empty (gen/vector gen-evidence 1 7))))

;; ---------------------------------------------------------------------------
;; The homomorphism
;; ---------------------------------------------------------------------------

;; THE THEOREM: certifying a concatenation equals composing the certificates.
;; This is what lets a composed pipeline inherit its witness without re-proving.
(defspec certify-is-a-monoid-homomorphism 400
  (prop/for-all [a gen-patch b gen-patch ev-for gen-evidence-fn]
    (= (prod/certify-patch (patch/concat-patch a b) ev-for)
       (cert/compose (prod/certify-patch a ev-for)
                     (prod/certify-patch b ev-for)))))

;; The unit maps to the unit: an empty patch changes nothing, so it is
;; vacuously behaviour-preserving.
(defspec certify-preserves-the-unit 100
  (prop/for-all [ev-for gen-evidence-fn]
    (= cert/identity-certificate
       (prod/certify-patch patch/empty-patch ev-for))))

;; Corollary: association of the concat tree cannot change the witness.
(defspec certification-is-association-invariant 300
  (prop/for-all [a gen-patch b gen-patch c gen-patch ev-for gen-evidence-fn]
    (= (prod/certify-patch (patch/concat-patch (patch/concat-patch a b) c) ev-for)
       (prod/certify-patch (patch/concat-patch a (patch/concat-patch b c)) ev-for))))

;; Corollary: the empty patch is absorbed on either side.
(defspec empty-patch-is-absorbed 200
  (prop/for-all [a gen-patch ev-for gen-evidence-fn]
    (let [c (prod/certify-patch a ev-for)]
      (and (= c (prod/certify-patch (patch/concat-patch patch/empty-patch a) ev-for))
           (= c (prod/certify-patch (patch/concat-patch a patch/empty-patch) ev-for))))))

;; Anchors are themselves a homomorphism into sets — this is what makes the
;; certificate's anchors trustworthy for a composite.
(defspec anchors-are-a-homomorphism 300
  (prop/for-all [a gen-patch b gen-patch ev-for gen-evidence-fn]
    (= (:anchors (prod/certify-patch (patch/concat-patch a b) ev-for))
       (into (:anchors (prod/certify-patch a ev-for))
             (:anchors (prod/certify-patch b ev-for))))))

;; Closure: every composite certificate is still a schema-valid Certificate.
(defspec composites-stay-valid-certificates 300
  (prop/for-all [a gen-patch b gen-patch ev-for gen-evidence-fn]
    (m/validate vschema/Certificate
                (prod/certify-patch (patch/concat-patch a b) ev-for))))

;; ---------------------------------------------------------------------------
;; The teeth: what the homomorphism BUYS, and what it forbids
;; ---------------------------------------------------------------------------

(deftest composite-never-outranks-its-weakest-part
  (testing "a ladder-proven part composed with a law-proven part yields the
            WEAKER witness — this is the case that pooling evidence gets wrong"
    (let [a      (patch/carto-patch :patch/replace-form {:qn "n/a" :new-body "(defn a [] 1)"})
          b      (patch/carto-patch :patch/replace-form {:qn "n/b" :new-body "(defn b [] 2)"})
          ev     {a {:iso {:ok {:isomorphic? true}} :types {:ok {}}}          ; :malli
                  b {:obligations #{cancel-law}
                     :proofs {cancel-law "fressian://deadbeef"}}}             ; :proof
          ev-for #(get ev % {})
          ab     (prod/certify-patch (patch/concat-patch a b) ev-for)]
      (is (= :malli (:tier ab)) "the meet, not the max")
      (is (= :proven (:verdict ab)))
      (is (= #{"n/a" "n/b"} (:anchors ab))))))

(deftest one-refuted-part-poisons-the-whole-pipeline
  (testing "a refuted part refutes every composite it appears in, at any depth"
    (let [good   (patch/carto-patch :patch/replace-form {:qn "n/good" :new-body "(defn g [] 1)"})
          bad    (patch/carto-patch :patch/replace-form {:qn "n/bad" :new-body "(defn b [] 2)"})
          ev     {good {:iso {:ok {:isomorphic? true}} :types {:ok {}}}
                  bad  {:iso {:ok {:isomorphic? false :broken-edges [{:from "x" :to "y"}]}}}}
          ev-for #(get ev % {})
          nested (patch/concat-patch good (patch/concat-patch good bad))]
      (is (= :refuted (:verdict (prod/certify-patch nested ev-for))))
      (is (= :refuted (:verdict (prod/certify-patch (patch/concat-patch bad good) ev-for)))))))
