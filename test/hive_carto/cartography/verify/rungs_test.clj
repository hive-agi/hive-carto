(ns hive-carto.cartography.verify.rungs-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [hive-carto.cartography.verify.port :as port]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-carto.cartography.verify.schema :as schema]
            [hive-carto.cartography.verify.saturated-fixture :as saturated-fixture]
            [hive-carto.cartography.verify.honest-fixture :as honest-fixture]))

;; Rung-2/4 fixtures: contracted fns in THIS ns (pure — safe for mi/check).
(defn fixture-inc [x] (inc x))
(m/=> fixture-inc [:=> [:cat :int] :int])

(defn fixture-neg
  "Deliberately violates its declared return schema for negative inputs."
  [x]
  (- x))
(m/=> fixture-neg [:=> [:cat [:int {:min 1}]] [:int {:min 0}]])

(def this-ns 'hive-carto.cartography.verify.rungs-test)

(defrecord FakeVerifier [rung key status]
  port/ICompileVerifier
  (report [_] {:rung rung :key key :label "fake" :available true :requires #{}})
  (verify [_ target] {:rung rung :key key :status status :target target :details {}}))

;; ---------------------------------------------------------------------------
;; Port laws over the registry-independent dispatcher
;; ---------------------------------------------------------------------------

(deftest run-ladder-dispatch-laws
  (let [vs [(->FakeVerifier 5 :proof :skip)
            (->FakeVerifier 1 :structural :ok)
            (->FakeVerifier 2 :malli :ok)]
        r  (rungs/run-ladder {:ns this-ns} {:verifiers vs})]
    (testing "reports come back bottom-up regardless of input order"
      (is (= [1 2 5] (mapv :rung (:reports r)))))
    (testing "highest-ok is the max :ok rung; :skip never fails the ladder"
      (is (= 2 (:highest-ok r)))
      (is (true? (:all-ok r))))
    (testing "a :fail report flips all-ok"
      (let [r2 (rungs/run-ladder {} {:verifiers (conj vs (->FakeVerifier 3 :typed :fail))})]
        (is (false? (:all-ok r2)))
        (is (= 2 (:highest-ok r2)))))
    (testing ":rungs filters by verifier key"
      (let [r3 (rungs/run-ladder {} {:verifiers vs :rungs #{:malli}})]
        (is (= [:malli] (mapv :key (:reports r3))))))
    (testing "empty/all-skip ladder is NOT all-ok — nothing verified ≠ verified clean"
      (let [r4 (rungs/run-ladder {} {:verifiers []})]
        (is (nil? (:highest-ok r4)))
        (is (false? (:all-ok r4))))
      (let [r5 (rungs/run-ladder {} {:verifiers [(->FakeVerifier 5 :proof :skip)]})]
        (is (nil? (:highest-ok r5)))
        (is (false? (:all-ok r5)))))
    (testing "≥1 :ok with the rest :skip is all-ok — a skip does not block a genuine pass"
      (let [r6 (rungs/run-ladder {} {:verifiers [(->FakeVerifier 1 :structural :ok)
                                                 (->FakeVerifier 5 :proof :skip)]})]
        (is (true? (:all-ok r6)))
        (is (= 1 (:highest-ok r6)))))))

(deftest reports-conform-to-schemas
  (doseq [v rungs/default-verifiers]
    (let [info (port/report v)
          rep  (port/verify v {:ns this-ns :file "no-such-file.clj"})]
      (is (m/validate schema/VerifierInfo info) (pr-str info))
      (is (m/validate schema/VerifyReport rep) (pr-str rep))))
  (is (m/validate schema/LadderReport
                  (rungs/run-ladder {:ns this-ns}
                                    {:verifiers [(->FakeVerifier 1 :structural :ok)]}))))

;; ---------------------------------------------------------------------------
;; Rung 1 — kondo against real fixture files
;; ---------------------------------------------------------------------------

(deftest kondo-verifier-real-lint
  (let [v     (rungs/->KondoVerifier {})
        dir   (doto (io/file (System/getProperty "java.io.tmpdir") "icv")
                (.mkdirs))
        clean (doto (io/file dir "clean_fixture.clj")
                (spit "(ns icv.clean-fixture)\n(defn f [x] (inc x))\n"))
        dirty (doto (io/file dir "dirty_fixture.clj")
                (spit "(ns icv.dirty-fixture)\n(defn f [x] (inc x))\n(f 1 2 3)\n"))]
    (try
      (testing "clean file discharges rung 1"
        (is (= :ok (:status (port/verify v {:file (str clean)})))))
      (testing "arity error fails rung 1"
        (let [rep (port/verify v {:file (str dirty)})]
          (is (= :fail (:status rep)))
          (is (pos? (get-in rep [:details :errors])))))
      (testing "no paths skips"
        (is (= :skip (:status (port/verify v {})))))
      (finally
        (.delete clean)
        (.delete dirty)
        (.delete dir)))))

;; ---------------------------------------------------------------------------
;; Rung 2 — malli contracts
;; ---------------------------------------------------------------------------

(deftest malli-contract-verifier
  (let [v (rungs/->MalliContractVerifier {})]
    (testing "ns with valid m/=> contracts discharges rung 2"
      (let [rep (port/verify v {:ns this-ns})]
        (is (= :ok (:status rep)))
        (is (<= 2 (get-in rep [:details :contracts])))))
    (testing "ns without contracts skips — absence of evidence, not refutation"
      (is (= :skip (:status (port/verify v {:ns 'clojure.set})))))
    (testing "no :ns skips"
      (is (= :skip (:status (port/verify v {})))))))

(deftest no-contracts-is-absence-of-evidence-not-refutation
  (testing "a ns with zero m/=> contracts SKIPS the malli rungs — the tier is
            capped, but the subject is not refuted"
    (let [target {:ns 'clojure.core.protocols}
          malli-r (port/verify (rungs/->MalliContractVerifier {}) target)
          gen-r   (port/verify (rungs/->MalliGenerativeVerifier {}) target)]
      (is (= :skip (:status malli-r)))
      (is (= :no-contracts (get-in malli-r [:details :reason])))
      (is (= :skip (:status gen-r)))
      (is (= :no-contracts (get-in gen-r [:details :reason]))))))

;; ---------------------------------------------------------------------------
;; Rung 4 — generative
;; ---------------------------------------------------------------------------

(deftest generative-verifier-catches-contract-violation
  (let [v   (rungs/->MalliGenerativeVerifier {})
        rep (port/verify v {:ns this-ns})]
    (testing "fixture-neg violates its return schema, so the ns fails"
      (is (= :fail (:status rep)))
      (is (some #(= "fixture-neg" (name %)) (get-in rep [:details :errors]))))
    (testing "no :ns skips"
      (is (= :skip (:status (port/verify v {})))))))

(deftest an-any-saturated-contract-cannot-discharge-a-rung
  ;; Same body, same real violation, differing only in whether the argument
  ;; position is pinned. Measured: the :any spelling passes mi/check ~70% of
  ;; runs, so a green there is a coin flip rather than evidence.
  (let [stub-ns    'hive-carto.cartography.verify.saturated-fixture
        honest-ns  'hive-carto.cartography.verify.honest-fixture
        gen        (rungs/->MalliGenerativeVerifier {})
        mal        (rungs/->MalliContractVerifier {})
        stub-gen   (port/verify gen {:ns stub-ns})
        honest-gen (port/verify gen {:ns honest-ns})
        stub-malli (port/verify mal {:ns stub-ns})]
    (testing "an all-weak argument list abstains from rung 4 rather than passing"
      (is (= :skip (:status stub-gen)))
      (is (= :any-saturated (get-in stub-gen [:details :reason])))
      (is (= '[stub] (get-in stub-gen [:details :saturated]))))
    (testing "the honest spelling of the SAME defect is refuted, deterministically"
      (is (= :fail (:status honest-gen)))
      (is (some #(= "honest" (name %)) (get-in honest-gen [:details :errors])))
      (testing "and is never reported as saturated"
        (is (= [] (get-in honest-gen [:details :saturated])))))
    (testing "rung 2 abstains on the same ground — well-formed, but constrains nothing"
      (is (= :skip (:status stub-malli)))
      (is (= :any-saturated (get-in stub-malli [:details :reason]))))
    (testing "a ns whose contracts are all pinned reports an empty saturated set,
              so the gate is not vacuously true everywhere"
      (is (= [] (get-in (port/verify mal {:ns this-ns}) [:details :saturated]))))))

;; ---------------------------------------------------------------------------
;; Rungs 3 + 5 — degradation and prover injection (DIP)
;; ---------------------------------------------------------------------------

(deftest typed-clojure-degrades-without-dependency
  (let [v (rungs/->TypedClojureVerifier {})]
    (when-not (:available (port/report v))
      (is (= :skip (:status (port/verify v {:ns this-ns})))))))

(deftest typed-clojure-verifier-with-checker
  (let [v (rungs/->TypedClojureVerifier {})]
    (when (:available (port/report v))
      (testing "well-typed ns discharges rung 3"
        (let [rep (port/verify v {:ns 'hive-carto.cartography.typed-check})]
          (is (= :ok (:status rep)) (pr-str (:details rep)))))
      (testing "type errors fail with structured evidence — no printer crash"
        (let [rep (port/verify v {:ns 'hive-carto.cartography.typed-fail-fixture})]
          (is (= :fail (:status rep)))
          (is (pos? (get-in rep [:details :errors])))
          (is (vector? (get-in rep [:details :type-errors])))
          (is (every? :message (get-in rep [:details :type-errors])))))
      (testing "ns without ^:typed.clojure opt-in SKIPS — the checker never ran,
                so zero errors is absence of evidence, not an :ok"
        (let [rep (port/verify v {:ns 'clojure.set})]
          (is (= :skip (:status rep)))
          (is (= :not-opted-in (get-in rep [:details :reason])))))
      (testing "reports stay schema-valid with real checker evidence"
        (doseq [target ['hive-carto.cartography.typed-check
                        'hive-carto.cartography.typed-fail-fixture
                        'clojure.set]]
          (is (m/validate schema/VerifyReport (port/verify v {:ns target}))))))))

(deftest ansatz-prover-is-injected
  (testing "no prover -> skip, not available"
    (let [v (rungs/->AnsatzProofVerifier {})]
      (is (false? (:available (port/report v))))
      (is (= :skip (:status (port/verify v {:file "proofs/x.clj"}))))))
  (testing "injected prover drives status + details"
    (let [seen (atom nil)
          v (rungs/->AnsatzProofVerifier
             {:prover (fn [t] (reset! seen t)
                        {:status :ok :details {:all-verified true :theorems 13}})})
          rep (port/verify v {:file "proofs/patch_algebra.clj"})]
      (is (true? (:available (port/report v))))
      (is (= :ok (:status rep)))
      (is (= 13 (get-in rep [:details :theorems])))
      (is (= "proofs/patch_algebra.clj" (:file @seen)))))
  (testing "throwing prover fails safely"
    (let [v (rungs/->AnsatzProofVerifier {:prover (fn [_] (throw (ex-info "boom" {})))})]
      (is (= :fail (:status (port/verify v {})))))))

;; ---------------------------------------------------------------------------
;; Registry contract (isolated via register!/deregister!)
;; ---------------------------------------------------------------------------

(deftest registry-is-open-for-extension
  (let [k :rungs-test-fake]
    (try
      (rungs/register! (->FakeVerifier 7 k :ok))
      (is (some #(= k (:key (port/report %))) (rungs/verifiers)))
      (testing "default five all registered and rung-sorted"
        (let [ks (mapv (comp :key port/report) (rungs/verifiers))]
          (is (= [:structural :malli :typed :generative :proof k]
                 (filterv #(contains? (set ks) %) [:structural :malli :typed :generative :proof k])))
          (is (apply <= (map (comp :rung port/report) (rungs/verifiers))))))
      (finally
        (rungs/deregister! k)))
    (is (not-any? #(= k (:key (port/report %))) (rungs/verifiers)))))