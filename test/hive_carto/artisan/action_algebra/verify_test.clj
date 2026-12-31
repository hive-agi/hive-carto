;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.action-algebra.verify-test
  "CARTO-RBT-B0 — honest behaviour-preservation verdict classification.
   Pure: synthetic Actions + synthetic verify Results, no oracle run."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.verify :as v]
            [hive-schemas.test :as hst]
            [hive-carto.test-support.contract-io :as cio]
            [clojure.test.check.generators :as gen]
            [malli.generator :as mg]))

(defn- action [variant] {:adt/type :Action :adt/variant variant :qn "foo/bar"})

(deftest requires-behavior-preserved-matches-action-laws
  (testing "the 4 behaviour-preserving verbs require it; make-pure does not"
    (is (v/requires-behavior-preserved? (action :action/rename-symbol)))
    (is (v/requires-behavior-preserved? (action :action/inline-form)))
    (is (v/requires-behavior-preserved? (action :action/move-form)))
    (is (v/requires-behavior-preserved? (action :action/extract-effect-to-boundary)))
    (is (not (v/requires-behavior-preserved? (action :action/make-pure))))))

(deftest make-pure-is-not-required
  (let [vd (v/classify (action :action/make-pure) (r/err :behavior/divergent {}))]
    (is (= :not-required (:verdict vd)) "make-pure never demands pre==post")
    (is (v/gate-ok? vd) "and so it always gates ok regardless of the oracle")))

(deftest sampled-equivalent-is-verified
  (let [vr (r/ok {:behavior-equivalent? true :samples-run 10 :unsamplable []})
        vd (v/classify (action :action/rename-symbol) vr)]
    (is (= :verified (:verdict vd)))
    (is (= 10 (:samples-run vd)))
    (is (v/gate-ok? vd))))

(deftest skipped-behavior-is-abstain-not-green
  (testing "structural ok but no samples (no fdef) => ABSTAIN, blocks the gate"
    (let [vr (r/ok {:isomorphic? true :behavior-equivalent? :skipped :mode :iso-only})
          vd (v/classify (action :action/inline-form) vr)]
      (is (= :abstain (:verdict vd)))
      (is (= :skipped (:behavior vd)))
      (is (not (v/gate-ok? vd)) "an unverified behaviour-preserving refactor must NOT pass"))))

(deftest partial-unsamplable-is-abstain
  (testing "equivalent on sampled qns but some anchor unsamplable => partial ABSTAIN"
    (let [vr (r/ok {:behavior-equivalent? true :samples-run 3
                    :unsamplable [{:qn "foo/uncovered" :reason :no-fdef}]})
          vd (v/classify (action :action/rename-symbol) vr)]
      (is (= :abstain (:verdict vd)))
      (is (= :partial (:behavior vd)))
      (is (= ["foo/uncovered"] (mapv :qn (:unsamplable vd))))
      (is (not (v/gate-ok? vd))))))

(deftest behaviour-divergence-is-divergent
  (let [vr (r/err :behavior/divergent {:behavior-equivalent? false
                                       :divergences [{:qn "foo/bar"}]})
        vd (v/classify (action :action/move-form) vr)]
    (is (= :divergent (:verdict vd)))
    (is (= :divergent (:behavior vd)))
    (is (= [{:qn "foo/bar"}] (:faults vd)))
    (is (not (v/gate-ok? vd)))))

(deftest iso-break-is-divergent-iso-broken
  (let [vr (r/err :iso/not-isomorphic {:missing-edges [["foo/bar" "foo/x"]]})
        vd (v/classify (action :action/rename-symbol) vr)]
    (is (= :divergent (:verdict vd)))
    (is (= :iso-broken (:behavior vd)))
    (is (not (v/gate-ok? vd)))))

(deftest oracle-incompletion-is-abstain-not-divergent
  (testing "an oracle that could NOT finish (e.g. budget) must ABSTAIN, never a confirmed fault"
    (let [vr (r/err :iso/budget-exhausted {:budget-ms 60000})
          vd (v/classify (action :action/rename-symbol) vr)]
      (is (= :abstain (:verdict vd)))
      (is (= :incomplete (:behavior vd)))
      (is (not (v/gate-ok? vd))))))

(deftest oracle-not-run-is-abstain
  (testing "nil verify-result (oracle threw / not run) => ABSTAIN for a required verb"
    (let [vd (v/classify (action :action/rename-symbol) nil)]
      (is (= :abstain (:verdict vd)))
      (is (= :not-run (:behavior vd)))
      (is (not (v/gate-ok? vd))))))

;; =============================================================================
;; Schema-derived facets (contracts in `verify`)
;; =============================================================================

;; THEOREM: only a CONFIRMED fault is :divergent, only an ok that is
;; equivalent, fully sampled and structurally decided is :verified; every
;; other outcome abstains.
(hst/deftrifecta-from-schema classify-required-is-honest
  v/classify-required
  {:in  (cio/in #'v/classify-required)
   :out (cio/out #'v/classify-required)
   :rel (fn [[vr] out]
          (case (:verdict out)
            :divergent (contains? #{:behavior/divergent :iso/not-isomorphic
                                    :iso/pre-graph-unavailable}
                                  (:error vr))
            :verified  (let [ok (:ok vr)]
                         (and (r/ok? vr)
                              (true? (:behavior-equivalent? ok))
                              (empty? (:unsamplable ok))
                              (not (:verify-inconclusive? ok))))
            :abstain   true
            false))
   :golden-path "test/golden/action-algebra/verify-classify-required.edn"
   :n-cases 8
   :num-tests 200})

;; THEOREM: classify answers :not-required exactly for a verb without
;; :law/behavior-preserved, and otherwise agrees with classify-required.
(hst/deftrifecta-from-schema classify-defers-to-the-law-set
  v/classify
  {:in  (cio/in #'v/classify)
   :out (cio/out #'v/classify)
   :rel (fn [[a vr] out]
          (if (v/requires-behavior-preserved? a)
            (= out (v/classify-required vr))
            (= :not-required (:verdict out))))
   :num-tests 200})

;; THEOREM: the gate opens for :verified and :not-required only.
(hst/deftrifecta-from-schema gate-opens-only-on-verified-or-not-required
  v/gate-ok?
  {:in  [:cat [:and {:gen/gen (gen/fmap (fn [[a vr]] (v/classify a vr))
                                        (gen/tuple (mg/generator v/ActionArg)
                                                   (mg/generator v/VerifyResult)))}
               v/BehaviorVerdict]]
   :out (cio/out #'v/gate-ok?)
   :rel (fn [[vd] out] (= out (contains? #{:verified :not-required} (:verdict vd))))
   :num-tests 200})
