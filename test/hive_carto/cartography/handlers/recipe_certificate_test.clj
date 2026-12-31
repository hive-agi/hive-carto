(ns hive-carto.cartography.handlers.recipe-certificate-test
  "The MCP recipe surface carries a certificate, and REFUSES to apply a refactor
   whose witness falls short of the requested tier.

   This is the test that proves the verify ladder is no longer an orphan island:
   it is reachable from the tool surface an agent actually calls."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-carto.cartography.recipes.core :as rc]
            [hive-carto.cartography.verify.proofs :as proofs]
            [hive-carto.cartography.handlers.recipes :as h]))

(def ^:dynamic *src-file* nil)

(def cancel-law :cancellation/add-remove-require)

(defn with-temp-source
  "A source file the eq-nil-to-nil-pred recipe actually matches."
  [f]
  (let [tmp (java.io.File/createTempFile "pccr_gate" ".clj")]
    (try
      (spit tmp "(ns pccr-gate-demo)\n(defn check [x] (= nil x))\n")
      (binding [*src-file* (.getAbsolutePath tmp)] (f))
      (finally (.delete tmp)))))

(defn with-declared-obligation
  "Declare that this recipe's rewrite instantiates a law, then restore the
   registry — tests must not leak into the live recipe registry."
  [f]
  (let [before (get @@(resolve 'hive-carto.cartography.recipes.core/recipes)
                    :eq-nil-to-nil-pred)]
    (try
      (swap! @(resolve 'hive-carto.cartography.recipes.core/recipes)
             update :eq-nil-to-nil-pred assoc :obligations #{cancel-law})
      (f)
      (finally
        (swap! @(resolve 'hive-carto.cartography.recipes.core/recipes)
               assoc :eq-nil-to-nil-pred before)))))

(defn with-empty-proof-index
  "The proof index is global mutable state: whether it holds an artifact for
   cancel-law depends on the :ansatz alias and on test ORDER. These tests are
   about the gate, not about ansatz — so they pin the evidence themselves and
   restore whatever was there."
  [f]
  (let [before (proofs/index)]
    (try
      (run! proofs/forget! (keys before))
      (f)
      (finally (run! proofs/register! (vals before))))))

(use-fixtures :each with-temp-source with-declared-obligation with-empty-proof-index)

(defn call [opts]
  (str (:text (h/handle-recipe (merge {:recipe "eq-nil-to-nil-pred" :file *src-file*} opts)))))

(deftest every-recipe-response-carries-a-certificate
  (testing "a plain scan response carries the witness"
    (let [body (call {})]
      (is (str/includes? body "\"certificate\""))
      (is (str/includes? body "\"matches\":1") "the recipe really matched")
      (is (str/includes? body "\"verdict\":\"proven\""))
      (is (str/includes? body "\"law-tier\":\"generative\"")
          "the declared law is the only witness — no ladder rung ran here")
      (is (str/includes? body "\"ladder-tier\":\"none\"")))))

(deftest apply-is-REFUSED-when-the-tier-falls-short
  (testing "requesting :proof on a :generative certificate refuses the apply"
    (let [body (call {:apply? true :preview? true :required-tier "proof"})]
      (is (str/includes? body "REFUSED"))
      (is (str/includes? body "below the requested :proof"))
      (is (not (str/includes? body "\"pipeline\":\"completed\""))
          "nothing was applied")))
  (testing "the refusal names the achieved tier so the caller can act"
    (is (str/includes? (call {:apply? true :preview? true :required-tier "proof"})
                       "tier=:generative"))))

(deftest a-registered-artifact-lifts-the-recipe-to-proof
  (testing "the recipe inherits the proof of the law it declares, and the
            :proof gate then opens for the same call that was refused above"
    (try
      (proofs/register! {:law-id cancel-law
                         :theorem 'cancel_pair_scancel
                         :artifact "fressian:sha256:test"
                         :prover :ansatz})
      (let [body (call {:apply? true :preview? true :required-tier "proof"})]
        (is (str/includes? body "\"law-tier\":\"proof\""))
        (is (str/includes? body "\"tier\":\"proof\""))
        (is (not (str/includes? body "REFUSED")))
        (is (str/includes? body "\"pipeline\":\"completed\"")))
      (finally (proofs/forget! cancel-law)))))

(deftest apply-proceeds-when-the-tier-is-discharged
  (testing "requesting a tier the certificate reaches lets the apply run"
    (let [body (call {:apply? true :preview? true :required-tier "generative"})]
      (is (str/includes? body "\"pipeline\":\"completed\""))
      (is (str/includes? body "\"certificate\"") "and the response still carries it")))
  (testing "the default required-tier is :none — back-compatible, ungated"
    (is (str/includes? (call {:apply? true :preview? true}) "\"pipeline\":\"completed\""))))
