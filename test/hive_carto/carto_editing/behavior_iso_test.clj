;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.behavior-iso-test
  "Tests for behavioral isomorphism — extends verify-isomorphism semantics
   to input/output equivalence."
  (:require [clojure.spec.alpha :as s]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.behavior-iso :as bi]))

;; =============================================================================
;; Goldens — classify-behavior-faults
;; =============================================================================

(deftest identity-refactor-no-divergence
  (testing "Same fn pre+post → no divergences"
    (let [pre  {"my.ns/inc" inc "my.ns/dec" dec}
          post {"my.ns/inc" inc "my.ns/dec" dec}
          samples {"my.ns/inc" [[1] [2] [10]]
                   "my.ns/dec" [[1] [2] [10]]}
          result (bi/classify-behavior-faults pre post samples)]
      (is (empty? (:divergences result)))
      (is (empty? (:arity-mismatches result)))
      (is (empty? (:unsamplable result))))))

(deftest output-changing-refactor-flagged
  (testing "inc → dec flips outputs → 3 divergences for 3 samples"
    (let [pre     {"my.ns/f" inc}
          post    {"my.ns/f" dec}
          samples {"my.ns/f" [[1] [2] [10]]}
          result  (bi/classify-behavior-faults pre post samples)]
      (is (= 3 (count (:divergences result))))
      (let [first-fault (first (:divergences result))]
        (is (= :behavior/output-divergence (:adt/variant first-fault)))
        (is (= 2 (:pre-output first-fault)))
        (is (= 0 (:post-output first-fault)))))))

(deftest one-throws-other-doesnt-flagged
  (testing "Pre throws / post returns → throws-divergence"
    (let [pre     {"my.ns/f" (fn [_] (throw (ex-info "boom" {})))}
          post    {"my.ns/f" (fn [_] 42)}
          samples {"my.ns/f" [["x"]]}
          result  (bi/classify-behavior-faults pre post samples)]
      (is (= 1 (count (:divergences result))))
      (is (= :behavior/throws-divergence
             (:adt/variant (first (:divergences result))))))))

(deftest same-throw-class-no-divergence
  (testing "Both throw same exception class → equivalent"
    (let [pre     {"my.ns/f" (fn [_] (throw (IllegalArgumentException. "a")))}
          post    {"my.ns/f" (fn [_] (throw (IllegalArgumentException. "b")))}
          samples {"my.ns/f" [["x"]]}
          result  (bi/classify-behavior-faults pre post samples)]
      (is (empty? (:divergences result))))))

(deftest different-throw-class-flagged
  (testing "Pre throws Foo / post throws Bar → throws-divergence"
    (let [pre     {"my.ns/f" (fn [_] (throw (IllegalArgumentException. "a")))}
          post    {"my.ns/f" (fn [_] (throw (NullPointerException.)))}
          samples {"my.ns/f" [["x"]]}
          result  (bi/classify-behavior-faults pre post samples)]
      (is (= 1 (count (:divergences result))))
      (is (= :behavior/throws-divergence
             (:adt/variant (first (:divergences result))))))))

(deftest missing-var-bucketed-as-unsamplable
  (testing "qn with no resolvable var → unsamplable, not divergence"
    (let [pre     {"my.ns/f" nil}
          post    {"my.ns/f" nil}
          samples {"my.ns/f" [[1]]}
          result  (bi/classify-behavior-faults pre post samples)]
      (is (empty? (:divergences result)))
      (is (= 1 (count (:unsamplable result)))))))

(deftest no-samples-bucketed-as-unsamplable
  (testing "qn with no sample inputs → unsamplable, not silent skip"
    (let [pre     {"my.ns/f" inc}
          post    {"my.ns/f" inc}
          samples {"my.ns/f" []}
          result  (bi/classify-behavior-faults pre post samples)]
      (is (empty? (:divergences result)))
      (is (= 1 (count (:unsamplable result))))
      (is (= :no-samples-supplied
             (:reason (first (:unsamplable result))))))))

(deftest nan-treated-as-equal
  (testing "Floating-point NaN equal to NaN under safe-eq?"
    (let [pre     {"my.ns/f" (fn [_] Double/NaN)}
          post    {"my.ns/f" (fn [_] Double/NaN)}
          samples {"my.ns/f" [["x"]]}
          result  (bi/classify-behavior-faults pre post samples)]
      (is (empty? (:divergences result))))))

;; =============================================================================
;; verify-behavior — public orchestrator
;; =============================================================================

(deftest verify-behavior-pre-snapshotted-equiv-mode
  (testing "Identity refactor returns r/ok with behavior-equivalent? true"
    (let [result (bi/verify-behavior {:anchor-qns    #{"clojure.core/inc"}
                                      :samples-by-qn {"clojure.core/inc"
                                                      [[1] [2] [3]]}
                                      :pre-bindings  {"clojure.core/inc" inc}})]
      (is (r/ok? result))
      (is (true? (get-in result [:ok :behavior-equivalent?])))
      (is (= 1 (get-in result [:ok :forms-checked])))
      (is (= 3 (get-in result [:ok :samples-run]))))))

(deftest verify-behavior-pre-snapshotted-divergent-mode
  (testing "Pre=dec post=inc returns r/err with divergences"
    (let [result (bi/verify-behavior {:anchor-qns    #{"clojure.core/inc"}
                                      :samples-by-qn {"clojure.core/inc" [[5]]}
                                      :pre-bindings  {"clojure.core/inc" dec}})]
      (is (r/err? result))
      (is (= :behavior/divergent (:error result)))
      (is (false? (:behavior-equivalent? result)))
      (is (= 1 (count (:divergences result))))
      (is (= 4 (-> result :divergences first :pre-output)))
      (is (= 6 (-> result :divergences first :post-output))))))

;; =============================================================================
;; Property — behavioral equivalence implies same output across samples
;; =============================================================================

(def ^:private gen-int-pair
  (gen/tuple gen/small-integer))

(deftest property-equivalent-fns-never-diverge
  (testing "If pre = post and both pure, classify yields zero divergences"
    (let [result (tc/quick-check
                  100
                  (prop/for-all [args (gen/vector gen-int-pair 1 20)]
                    (let [pre  {"my.ns/+1" inc}
                          post {"my.ns/+1" inc}
                          out  (bi/classify-behavior-faults
                                pre post {"my.ns/+1" args})]
                      (empty? (:divergences out)))))]
      (is (:result result) (str "shrunk: " (:shrunk result))))))

(deftest property-different-fns-always-diverge
  (testing "If pre ≠ post for every input, every sample must produce a fault"
    (let [;; pre = #(* 2 %), post = #(+ 2 %); for x ≠ 2 they differ
          pre       {"my.ns/g" #(* 2 %)}
          post      {"my.ns/g" #(+ 2 %)}
          gen-input (gen/such-that #(not= 2 (first %))
                                   (gen/tuple gen/small-integer))
          result    (tc/quick-check
                     100
                     (prop/for-all [args (gen/vector gen-input 1 10)]
                       (let [out (bi/classify-behavior-faults
                                  pre post {"my.ns/g" args})]
                         (= (count args) (count (:divergences out))))))]
      (is (:result result) (str "shrunk: " (:shrunk result))))))

;; =============================================================================
;; Mutation-style — comparator must catch a planted divergence
;; =============================================================================

(deftest mutation-comparator-must-catch-output-flip
  (testing "Planted divergence (pre returns 1, post returns 2) MUST be flagged.
            If safe-eq? regresses to (constantly true), this test fails."
    (let [pre     {"my.ns/k" (constantly 1)}
          post    {"my.ns/k" (constantly 2)}
          samples {"my.ns/k" [["any"]]}
          result  (bi/classify-behavior-faults pre post samples)]
      ;; Mutation kill: a buggy comparator that returns true for everything
      ;; would empty :divergences here.
      (is (seq (:divergences result))
          "comparator regression — output flip went undetected"))))

(deftest mutation-comparator-must-not-flag-equal
  (testing "Equal outputs MUST NOT produce a fault. If safe-eq? regresses to
            (constantly false), this test fails."
    (let [pre     {"my.ns/k" (constantly 42)}
          post    {"my.ns/k" (constantly 42)}
          samples {"my.ns/k" [["any"]]}
          result  (bi/classify-behavior-faults pre post samples)]
      (is (empty? (:divergences result))
          "comparator regression — equal outputs flagged as divergent"))))

;; =============================================================================
;; B3 — Floating-point epsilon comparator
;; =============================================================================

(deftest epsilon-tolerates-fp-rounding
  (testing "0.1+0.2 vs 0.3 → strict = flags divergence; epsilon=1e-9 absolves"
    (let [pre     {"my.ns/f" (fn [_] (+ 0.1 0.2))}
          post    {"my.ns/f" (fn [_] 0.3)}
          samples {"my.ns/f" [[:any]]}
          strict  (bi/classify-behavior-faults pre post samples)
          loose   (bi/classify-behavior-faults pre post samples
                                                {:eq? (#'bi/pick-eq-fn 1e-9)})]
      (is (= 1 (count (:divergences strict)))
          "strict comparator must catch fp rounding divergence")
      (is (empty? (:divergences loose))
          "epsilon comparator must absolve fp rounding within tolerance"))))

(deftest epsilon-still-catches-real-divergence
  (testing "Even with epsilon, a 1.0 gap must surface as divergence"
    (let [pre     {"my.ns/f" (fn [x] (+ x 1.0))}
          post    {"my.ns/f" (fn [x] (+ x 2.0))}
          samples {"my.ns/f" [[0.0]]}
          loose   (bi/classify-behavior-faults pre post samples
                                                {:eq? (#'bi/pick-eq-fn 1e-6)})]
      (is (= 1 (count (:divergences loose)))
          "epsilon must not mask true behavioral divergence"))))

(deftest epsilon-recurses-into-collections
  (testing "Vector of floats — each element compared with tolerance"
    (let [pre     {"my.ns/f" (fn [_] [1.0 2.0 (+ 0.1 0.2)])}
          post    {"my.ns/f" (fn [_] [1.0 2.0 0.3])}
          samples {"my.ns/f" [[:any]]}
          loose   (bi/classify-behavior-faults pre post samples
                                                {:eq? (#'bi/pick-eq-fn 1e-9)})]
      (is (empty? (:divergences loose))))))

(deftest verify-behavior-honors-epsilon
  (testing ":epsilon opt at the public API absolves fp rounding"
    (let [;; Use a synthetic qn whose pre-binding produces fp-noise
          ;; that strict = would flag; epsilon must absolve.
          qn      "fp-iso.test/sum"
          pre-fn  (fn [_] (+ 0.1 0.2))
          ;; post-binding (current state) = 0.3 exactly.
          ;; pre-snapshotted mode: we inject pre-fn directly.
          result  (with-redefs [bi/snapshot-bindings (constantly {qn (fn [_] 0.3)})]
                    (bi/verify-behavior
                     {:anchor-qns    #{qn}
                      :samples-by-qn {qn [[:any]]}
                      :pre-bindings  {qn pre-fn}
                      :epsilon       1e-9}))]
      (is (r/ok? result))
      (is (true? (get-in result [:ok :behavior-equivalent?]))))))

;; =============================================================================
;; B4 — Impure-fn auto-skip + explicit :skip-qns
;; =============================================================================

(deftest classify-honors-skipped-qns-bucket
  (testing ":skipped-qns opt buckets directly as :unsamplable :reason :skipped"
    (let [pre     {"my.ns/io-fn" (fn [_] (rand))}
          post    {"my.ns/io-fn" (fn [_] (rand))}
          samples {"my.ns/io-fn" [[1] [2]]}
          result  (bi/classify-behavior-faults pre post samples
                                               {:skipped-qns #{"my.ns/io-fn"}})]
      (is (empty? (:divergences result))
          "skipped fn must not be invoked for comparison")
      (is (= 1 (count (:unsamplable result))))
      (is (= :skipped (:reason (first (:unsamplable result))))))))

(defn ^:impure ^:no-doc behavior-iso-test-impure-fn
  "Test fixture: declared impure via metadata so partition-skipped excludes it."
  [_x] (rand))

(deftest verify-behavior-auto-skips-impure-meta
  (testing "Vars with ^:impure metadata are auto-skipped by verify-behavior"
    (let [qn "hive-carto.carto-editing.behavior-iso-test/behavior-iso-test-impure-fn"
          result (bi/verify-behavior
                  {:anchor-qns    #{qn}
                   :samples-by-qn {qn [[1] [2]]}
                   :pre-bindings  {qn (fn [_] 0)}})]
      (is (r/ok? result))
      (is (true? (get-in result [:ok :behavior-equivalent?])))
      (let [unsamp (get-in result [:ok :unsamplable])]
        (is (some #(and (= qn (:qn %)) (= :skipped (:reason %))) unsamp)
            "auto-skipped impure fn must surface as :reason :skipped")))))

(deftest verify-behavior-honors-explicit-skip-qns
  (testing ":skip-qns explicit list bypasses comparison"
    (let [pre     {"my.ns/divergent" inc}
          result  (bi/verify-behavior
                   {:anchor-qns    #{"my.ns/divergent"}
                    :samples-by-qn {"my.ns/divergent" [[1] [2]]}
                    :pre-bindings  pre
                    :skip-qns      ["my.ns/divergent"]})]
      (is (r/ok? result))
      (is (true? (get-in result [:ok :behavior-equivalent?]))))))

;; =============================================================================
;; B2 — spec.gen sample auto-generation
;; =============================================================================

(defn behavior-iso-test-spec-fn
  "Fixture for fdef-driven sample generation."
  [x] (inc x))

(s/fdef behavior-iso-test-spec-fn
  :args (s/cat :x int?)
  :ret int?)

(defn behavior-iso-test-no-fdef-fn
  "Fixture: real var, no fdef registered."
  [x] (inc x))

(deftest auto-gen-fills-samples-from-fdef
  (testing ":auto-gen? true → samples generated from clojure.spec/fdef"
    (let [qn "hive-carto.carto-editing.behavior-iso-test/behavior-iso-test-spec-fn"
          ;; Identity refactor — pre-fn = post-fn = inc.
          result (bi/verify-behavior
                  {:anchor-qns    #{qn}
                   :pre-bindings  {qn behavior-iso-test-spec-fn}
                   :auto-gen?     true
                   :sample-count  5})]
      (is (r/ok? result))
      (is (true? (get-in result [:ok :behavior-equivalent?])))
      (is (= 5 (get-in result [:ok :samples-run]))
          "auto-gen must produce :sample-count samples"))))

(deftest auto-gen-falls-through-when-no-fdef
  (testing "no fdef → no samples generated; qn surfaces as :no-samples-supplied"
    (let [qn "hive-carto.carto-editing.behavior-iso-test/behavior-iso-test-no-fdef-fn"
          result (bi/verify-behavior
                  {:anchor-qns    #{qn}
                   :pre-bindings  {qn behavior-iso-test-no-fdef-fn}
                   :auto-gen?     true})]
      ;; No fdef → samples-by-qn stays empty for qn → :no-samples-supplied
      ;; bucketed as :unsamplable. behavior-equivalent? still true (no
      ;; divergences fired).
      (is (r/ok? result))
      (is (true? (get-in result [:ok :behavior-equivalent?])))
      (let [unsamp (get-in result [:ok :unsamplable])]
        (is (some #(and (= qn (:qn %)) (= :no-samples-supplied (:reason %)))
                  unsamp))))))

(deftest auto-gen-respects-explicit-samples
  (testing "explicit samples-by-qn entry not overwritten by auto-gen"
    (let [qn "hive-carto.carto-editing.behavior-iso-test/behavior-iso-test-spec-fn"
          result (bi/verify-behavior
                  {:anchor-qns    #{qn}
                   :samples-by-qn {qn [[1] [2] [3]]}
                   :pre-bindings  {qn behavior-iso-test-spec-fn}
                   :auto-gen?     true
                   :sample-count  20})]
      (is (r/ok? result))
      (is (= 3 (get-in result [:ok :samples-run]))
          "explicit samples (count 3) win over auto-gen :sample-count 20"))))

(comment
  (clojure.test/run-tests 'hive-carto.carto-editing.behavior-iso-test))
