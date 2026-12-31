(ns hive-carto.cartography.verify.ansatz-port-test
  "The :proof rung.

   Under plain :test, ansatz is NOT on the classpath — the rung must SKIP and no
   law may reach :proof. That degradation is the honest default and is asserted
   unconditionally.

   Under :test:ansatz the real kernel runs: the theorems are installed,
   kernel-checked, and registered. Those assertions are guarded on
   `available?`, and when it is false the guarded test SKIPS by name rather than
   asserting a tautology — run `clojure -M:test:ansatz` to exercise them."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.algebra.laws :as laws]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.test-support.carto-isolation :as iso]
            [hive-carto.cartography.verify.ansatz-port :as ap]
            [hive-carto.cartography.verify.producer :as prod]
            [hive-carto.cartography.verify.proofs :as proofs]))

(def pilot-law :cancellation/add-remove-require)

(deftest law-theorem-mapping-is-honest
  (testing "every mapped law is a real, behaviour-preserving law"
    (doseq [[law-id theorem] ap/law->theorem]
      (let [law (laws/by-id law-id)]
        (is (some? law) (str law-id " is not a known algebra law"))
        (is (:law/preserves-behavior? law)
            (str law-id " does not preserve behaviour — it must not be provable"))
        (is (symbol? theorem)))))

  (testing "the pilot law is mapped to its ansatz theorem"
    (is (= 'cancel_pair_scancel (get ap/law->theorem pilot-law)))))

(deftest unproven-results-never-reach-the-index
  (testing "a theorem that did NOT kernel-verify yields no artifact"
    (let [res {:all-verified false
               :results {"cancel_pair_scancel" false
                         "pconcat_assoc" true}}
          arts (ap/results->artifacts res "fressian:sha256:abc")]
      (is (= [:monoid/associativity] (mapv :law-id arts))
          "only the verified theorem produced an artifact")
      (is (every? #(= :ansatz (:prover %)) arts))))

  (testing "an empty result set registers nothing"
    (is (empty? (ap/results->artifacts {:results {}} "ref")))))

(deftest without-ansatz-the-rung-skips
  (testing "when the prover is absent the rung SKIPS — it never passes"
    (when-not (ap/available?)
      (let [res (ap/verify-laws!)]
        (is (= :dependency-missing (:reason res)))
        (is (false? (:all-verified res))))
      (is (= :skip (:status (ap/prover {:law pilot-law}))))))

  (testing "and no law reaches :proof on an empty index — the honest default"
    (is (empty? (laws/obligations-at-tier :proof {})))
    (is (= :generative (laws/law->tier (laws/by-id pilot-law) {})))))

(deftest csimp-status-maps-the-kernel-verdict
  (testing "an injected define-csimp that returns cleanly => :ok, f->g licensed"
    (let [r (ap/csimp-status
             (fn [_ _ _ _] :installed)
             {:csimp {:eq-name 'addzero-elim :params '[]
                      :prop '(= (forall [_ :- Nat] Nat) addZero ident)
                      :tactics '[(rfl)]}})]
      (is (= :ok (:status r)))
      (is (true? (get-in r [:details :licensed])))
      (is (= :ansatz (get-in r [:details :prover])))))

  (testing "a define-csimp that THROWS (non-equivalent g) => :fail with the message"
    (let [r (ap/csimp-status
             (fn [_ _ _ _] (throw (ex-info "sides not defeq" {})))
             {:csimp {:eq-name 'bogus}})]
      (is (= :fail (:status r)))
      (is (= :not-kernel-verified (get-in r [:details :reason])))
      (is (re-find #"csimp rejected" (get-in r [:details :message])))))

  (testing "nil define-csimp (ansatz absent) => :skip, never a pass"
    (let [r (ap/csimp-status nil {:csimp {:eq-name 'x}})]
      (is (= :skip (:status r)))
      (is (= :dependency-missing (get-in r [:details :reason]))))))

(deftest prover-routes-a-csimp-obligation-to-the-csimp-path
  (testing "a :csimp target with ansatz absent SKIPS (dependency-missing) —
            the ladder's top rung answers for the equivalence obligation without
            touching the law/algebra path, which still SKIPS the same way"
    (when-not (ap/available?)
      (let [c (ap/prover {:csimp {:eq-name 'x}})]
        (is (= :skip (:status c)))
        (is (= :dependency-missing (get-in c [:details :reason]))))
      (is (= :skip (:status (ap/prover {:law pilot-law})))))))

;; ---------------------------------------------------------------------------
;; The real thing. Only under -M:test:ansatz.
;; ---------------------------------------------------------------------------

(deftest ^:ansatz ansatz-mints-a-real-proof-certificate
  (if-not (ap/available?)
    (iso/skip-note! "ansatz-mints-a-real-proof-certificate"
                    "ansatz is not on this classpath — run -M:test:ansatz to exercise the proof rung")
    (let [{:keys [registered all-verified artifact]} (ap/install-proofs!)
          index (proofs/index)]
      (testing "the patch-algebra theorems kernel-check in ansatz"
        (is all-verified)
        (is (contains? (set registered) pilot-law)))

      (testing "the artifact is content-addressed to the proof SOURCE, so the
                witness names something a third party can re-derive"
        (is (re-find #"^ansatz:sha256:[0-9a-f]{64}$" artifact))
        (is (= artifact (ap/artifact-ref)) "and it is stable across calls"))

      (testing "the kernel runs ONCE per source per JVM — a second call replays"
        (is (:replayed (ap/verify-laws!)))
        (is (false? (:replayed (ap/verify-laws! {:force? true})))
            "and :force? re-checks rather than trusting the memo")
        (is (= (:results (ap/verify-laws!))
               (:results (ap/verify-laws! {:force? true})))
            "the replayed result is the result the kernel gives"))

      (testing "a kernel-verified law now reaches :proof — and ONLY via ansatz"
        (is (= :proof (laws/law->tier (laws/by-id pilot-law) index)))
        (is (proofs/proven? pilot-law)))

      (testing "a patch instantiating the proven law inherits a :proof witness
                without re-running the prover"
        (let [p    (patch/carto-patch :patch/replace-form
                                      {:qn "n/f" :new-body "(defn f [] 1)"})
              cert (prod/patch->certificate
                    p {:iso {:ok {:isomorphic? true}}
                       :obligations #{pilot-law}
                       :proofs index})]
          (is (= :proof (:tier cert)))
          (is (= :proven (:verdict cert)))))

      (testing "the prover answers for the pilot law by name"
        (let [r (ap/prover {:law pilot-law})]
          (is (= :ok (:status r)))
          (is (= 'cancel_pair_scancel (get-in r [:details :theorem])))
          (is (= :ansatz (get-in r [:details :prover])))))

      (testing "a law with no ansatz theorem is SKIPPED, never assumed"
        (is (= :skip (:status (ap/prover {:law :commutativity/disjoint-resources}))))))))