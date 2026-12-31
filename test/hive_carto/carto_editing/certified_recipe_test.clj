(ns hive-carto.carto-editing.certified-recipe-test
  "The recipe morphism Spec -> (Patch x Certificate), and the loud tier gate.

   Hand-written: what a schema cannot state — that a recipe inherits the proof
   tier of the law it declares, that composing certified recipes agrees with
   certifying the composed patch (the functor law at the recipe layer), and
   that the gate REFUSES rather than downgrades silently."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.recipe :as recipe]
            [hive-carto.carto-editing.certified-recipe :as cr]
            [hive-carto.cartography.verify.certificate :as cert]
            [hive-shape.rewrite.try-catch :as tc]))

(def cancel-law :cancellation/add-remove-require)
(def artifact {cancel-law "fressian://deadbeef"})
(def ok-iso {:iso {:ok {:isomorphic? true}}})

;; A recipe that DECLARES the law its rewrite instantiates.
(recipe/defrecipe cert-test-cancel
  "add-then-remove a require — an instance of the cancellation law"
  {:tags [:test] :obligations #{cancel-law}}
  [{:keys [file]}]
  (patch/concat-patch
   (patch/carto-patch :patch/add-require {:file file :ns "some.ns" :as nil})
   (patch/carto-patch :patch/remove-require {:file file :ns "some.ns"})))

;; A recipe that declares NOTHING — it may only lean on ladder evidence.
(recipe/defrecipe cert-test-plain
  "replace a form, claiming no law"
  {:tags [:test]}
  [{:keys [qn]}]
  (patch/carto-patch :patch/replace-form {:qn qn :new-body "(defn f [] 1)"}))

(defn run-it [rname params ev]
  (:ok (cr/run-certified rname params ev)))

(deftest recipe-declares-the-law-it-applies
  (testing "a recipe's declared obligations reach the certificate"
    (is (= #{cancel-law} (cr/recipe-obligations :cert-test-cancel)))
    (is (= #{} (cr/recipe-obligations :cert-test-plain))))
  (testing "an undeclared recipe claims no law"
    (is (= #{} (:obligations (:certificate (run-it :cert-test-plain {:qn "n/f"} ok-iso)))))))

(deftest law-proof-is-inherited-by-the-recipe
  (testing "without an ansatz artifact the declared law is only :generative"
    (is (= :generative (:tier (:certificate (run-it :cert-test-cancel {:file "/x.clj"} ok-iso))))))
  (testing "WITH an ansatz artifact the recipe inherits the :proof witness —
            no prover is re-run for this patch"
    (let [c (:certificate (run-it :cert-test-cancel {:file "/x.clj"}
                                  (assoc ok-iso :proofs artifact)))]
      (is (= :proof (:tier c)))
      (is (= :proven (:verdict c)))
      (is (= #{cancel-law} (:obligations c))))))

(deftest unknown-recipe-is-an-error-not-a-certificate
  (testing "a failed recipe never yields a certificate"
    (let [res (cr/run-certified :no-such-recipe {} ok-iso)]
      (is (contains? res :error))
      (is (not (contains? res :ok))))))

(deftest composing-certified-recipes-obeys-the-functor-law
  (testing "composing two certified runs = certifying their concatenated patch"
    (let [a (run-it :cert-test-cancel {:file "/a.clj"} (assoc ok-iso :proofs artifact))
          b (run-it :cert-test-plain  {:qn "n/f"}      ok-iso)
          composed (cr/compose-certified [a b])]
      ;; the composite is the MEET: b's ladder-only :structural drags the
      ;; :proof-tier a down. Nothing is silently upgraded.
      (is (= :structural (:tier (:certificate composed))))
      (is (= (cert/compose (:certificate a) (:certificate b))
             (:certificate composed))))))

(deftest gate-refuses-loudly
  (let [weak   (run-it :cert-test-cancel {:file "/x.clj"} ok-iso)                    ; :generative
        strong (run-it :cert-test-cancel {:file "/x.clj"} (assoc ok-iso :proofs artifact))] ; :proof
    (testing "a certificate that reaches the requested tier passes"
      (is (contains? (cr/gate weak :generative) :ok))
      (is (contains? (cr/gate strong :proof) :ok))
      (is (contains? (cr/gate strong :structural) :ok) "and everything below it"))
    (testing "a shortfall REFUSES — it does not warn and apply"
      (let [res (cr/gate weak :proof)]
        (is (= :certificate/tier-downgrade (:error res)))
        (is (not (contains? res :ok)))
        (is (= 1 (:shortfall res))
            "shortfall is reported so the caller knows how far short it fell")))
    (testing "a REFUTED certificate is refused even when nothing was required —
              refutation is evidence against, not merely absent evidence"
      (let [refuted (assoc-in weak [:certificate :verdict] :refuted)
            res     (cr/gate refuted :none)]
        (is (= :certificate/refuted (:error res)))
        (is (not (contains? res :ok)))))))

(deftest try-catch-classifier-re-expressed-as-a-certificate
  (testing "the classifier's hand-rolled :needs-review gate becomes a VERDICT"
    (let [c (tc/classification->certificate
             {:kind :needs-review :confidence 0.0
              :details {:reason "catch body references exception binding"}})]
      (is (= :needs-review (:verdict c)))
      (is (= :none (:tier c)))))

  (testing "a needs-review certificate is refused even when NOTHING is required
            — a human gate that asking for nothing bypasses is not a gate"
    (let [certified {:patch patch/empty-patch
                     :certificate (tc/classification->certificate
                                   {:kind :needs-review :confidence 0.0 :details {}})}
          res (cr/gate certified :none)]
      (is (= :certificate/needs-review (:error res)))
      (is (not (contains? res :ok)))))

  (testing "confidence is NOT a witness — a 0.9-confidence rewrite is still
            :unknown at tier :none until a rung actually discharges it"
    (let [c (tc/classification->certificate
             {:kind :rescue :confidence 0.9 :details {:fallback "nil"}})]
      (is (= :unknown (:verdict c)))
      (is (= :none (:tier c)))
      (is (= 0.9 (get-in c [:evidence :confidence]))
          "the confidence is kept as evidence, never promoted to a tier")))

  (testing "an :unknown (heuristic) rewrite still applies when nothing is
            required, but is refused the moment any tier is demanded"
    (let [certified {:patch patch/empty-patch
                     :certificate (tc/classification->certificate
                                   {:kind :rescue :confidence 0.9 :details {}})}]
      (is (contains? (cr/gate certified :none) :ok))
      (is (= :certificate/tier-downgrade (:error (cr/gate certified :structural)))))))