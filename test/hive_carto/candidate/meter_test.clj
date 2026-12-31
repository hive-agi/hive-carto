(ns hive-carto.candidate.meter-test
  "Cold proofs for materialization metering and the basis-keyed observation
   cache.

   The overlay is the EFFECT BOUNDARY, so it is the one thing stubbed. Its
   refusal SHAPES are pinned against the real WorkingTreeOverlay first, and
   both of those refusals return before any op runs, so nothing here writes to
   a working tree."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.meter :as meter]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.candidate.overlay :as overlay]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def ^:private a-patch
  (patch/carto-patch :patch/replace-form
                     {:qn "demo.monolith/a"
                      :new-body "(defn a [] :pure)"}))

(def ^:private clean-receipt
  (overlay/receipt {:files []
                    :ops-total 1
                    :ops-applied 1
                    :rollback-ok? true
                    :materialized? true}))

(def ^:private partial-receipt
  "A patch that applied one op and was rolled back: files WERE written."
  (overlay/receipt {:files ["src/demo/monolith.clj"]
                    :ops-total 2
                    :ops-applied 1
                    :rollback-ok? true
                    :materialized? false}))

;;; ---------------------------------------------------------------------------
;;; Stubs — every shape below is pinned against the real overlay by the first
;;; deftest, so none of them is a guess.
;;; ---------------------------------------------------------------------------

(defrecord PreflightRefusal [error]
  overlay/ICandidateOverlay
  (run-overlay [_ _request _body-fn]
    (r/err error {:scope "meter-test"})))

(defrecord PartialApply []
  overlay/ICandidateOverlay
  (run-overlay [_ _request _body-fn]
    (assoc (r/err :overlay/materialization-failed {:scope "meter-test"})
           :overlay/receipt partial-receipt)))

(defrecord ThrowingOverlay []
  overlay/ICandidateOverlay
  (run-overlay [_ _request _body-fn]
    (throw (ex-info "tree half applied" {}))))

(defrecord WorldPerCallOverlay [worlds calls]
  overlay/ICandidateOverlay
  (run-overlay [_ _request _body-fn]
    (let [n (dec (swap! calls inc))]
      (r/ok {:overlay/receipt clean-receipt
             :overlay/value
             {:observation/world (nth worlds (mod n (count worlds)))
              :observation/iso (r/ok {:isomorphic? true})
              :observation/behavior nil
              :observation/files []}}))))

(defn- observer-over
  [port]
  (observe/->OverlayPatchObserver "meter-test" "/nonexistent" port (atom {})))

;;; ---------------------------------------------------------------------------
;;; What a materialize/restore CYCLE is
;;; ---------------------------------------------------------------------------

(deftest the-real-overlays-preflight-refusals-carry-no-receipt
  (testing "both refusals return BEFORE any op runs, so nothing is written"
    (let [port (:ok (overlay/working-tree-overlay "meter-test" (constantly nil)))
          empty-result (overlay/run-overlay port {:overlay/patch nil}
                                            (fn [_] (r/ok :never)))
          unresolvable (overlay/run-overlay port {:overlay/patch a-patch}
                                            (fn [_] (r/ok :never)))]
      (is (= :overlay/empty-patch (:error empty-result)))
      (is (nil? (:overlay/receipt empty-result))
          "no receipt — the tree was never touched")
      (is (= :overlay/unresolvable-targets (:error unresolvable)))
      (is (nil? (:overlay/receipt unresolvable))
          "no receipt — the tree was never touched"))))

(deftest attempts-and-materializations-are-two-different-readings
  (let [m (meter/atom-meter)
        run! (fn [inner]
               (overlay/run-overlay
                (:ok (meter/metered-overlay inner m))
                {:overlay/patch a-patch}
                (fn [_] (r/ok :body))))]
    (run! (->PreflightRefusal :overlay/empty-patch))
    (run! (->PreflightRefusal :overlay/unresolvable-targets))
    (run! (->WorldPerCallOverlay [(fixtures/sealed-world "e")] (atom 0)))
    (run! (->PartialApply))
    (is (= {:meter/status :measured :meter/value 4} (meter/attempts m))
        "every call is an attempt")
    (is (= {:meter/status :measured :meter/value 2} (meter/reading m))
        "only the two calls that reached the tree are cycles")))

(deftest an-unknown-cycle-is-counted-never-assumed-clean
  (let [m (meter/atom-meter)
        metered (:ok (meter/metered-overlay (->ThrowingOverlay) m))]
    (is (thrown? Exception
                 (overlay/run-overlay metered {:overlay/patch a-patch}
                                      (fn [_] (r/ok :body)))))
    (is (= {:meter/status :measured :meter/value 1} (meter/reading m))
        "a throw may have left the tree half applied; that is not a zero")))

;;; ---------------------------------------------------------------------------
;;; An abstention is never proof
;;; ---------------------------------------------------------------------------

(deftest only-a-measured-zero-can-carry-the-invariant
  (is (false? (m/validate meter/ZeroMaterializations meter/unwired))
      "an unwired meter cannot occupy a ZeroMaterializations field")
  (is (true? (m/validate meter/ZeroMaterializations
                         {:meter/status :measured :meter/value 0})))
  (is (false? (m/validate meter/ZeroMaterializations
                          {:meter/status :measured :meter/value 1})))
  (is (false? (meter/measured-zero? meter/unwired)))
  (is (true? (meter/measured-zero? (meter/measured 0)))))

(deftest an-unwired-meter-abstains-and-is-refused-where-proof-is-required
  (is (= {:meter/status :abstain :meter/reason :meter/unwired}
         (meter/reading nil)))
  (is (= {:meter/status :abstain :meter/reason :meter/unwired}
         (meter/reading :not-a-meter)))
  (is (not (contains? (meter/reading nil) :meter/value)))
  (is (= :meter/unwired (:error (meter/require-meter nil))))
  (is (= :meter/unwired (:error (meter/require-meter :not-a-meter))))
  (is (r/ok? (meter/require-meter (meter/atom-meter)))))

(deftest the-delta-of-an-unobserved-span-abstains
  (is (= (meter/measured 3)
         (meter/delta (meter/measured 1) (meter/measured 4))))
  (is (= meter/unwired (meter/delta meter/unwired (meter/measured 4))))
  (is (= meter/unwired (meter/delta (meter/measured 1) meter/unwired))))

(deftest a-decorator-over-a-non-overlay-or-non-meter-is-refused
  (is (= :meter/invalid-overlay
         (:error (meter/metered-overlay :not-an-overlay (meter/atom-meter)))))
  (is (= :meter/invalid-meter
         (:error (meter/metered-overlay
                  (->PreflightRefusal :overlay/empty-patch) :nope)))))

;;; ---------------------------------------------------------------------------
;;; The basis-keyed cache — asserted on VALUES, not only on counts
;;; ---------------------------------------------------------------------------

(deftest two-bases-are-two-observations-not-two-counts
  (let [world-e (fixtures/sealed-world "e")
        world-f (fixtures/sealed-world "f")
        m (meter/atom-meter)
        port (observer-over
              (:ok (meter/metered-overlay
                    (->WorldPerCallOverlay [world-e world-f] (atom 0)) m)))
        first-a (observe/observe-patch! port a-patch "base-a")
        at-b (observe/observe-patch! port a-patch "base-b")
        second-a (observe/observe-patch! port a-patch "base-a")]
    (testing "each observation is a real observation of its own basis"
      (is (r/ok? first-a) (pr-str first-a))
      (is (r/ok? at-b) (pr-str at-b))
      (is (= world-e (:observation/world (:ok first-a))))
      (is (= world-f (:observation/world (:ok at-b))))
      (is (not= (:observation/world (:ok first-a))
                (:observation/world (:ok at-b)))
          "one patch from two departure worlds is two target worlds"))
    (testing "the second ask at a KNOWN basis returns that basis's answer"
      (is (= first-a second-a))
      (is (some? (:observation/world (:ok second-a)))))
    (is (= {:meter/status :measured :meter/value 2} (meter/reading m))
        "two cycles: the repeat at base-a read the cache")))

(deftest a-cache-hit-is-not-a-materialization
  (let [m (meter/atom-meter)
        port (observer-over
              (:ok (meter/metered-overlay
                    (->WorldPerCallOverlay [(fixtures/sealed-world "e")]
                                           (atom 0))
                    m)))]
    (dotimes [_ 4] (observe/observe-patch! port a-patch "base-a"))
    (is (= {:meter/status :measured :meter/value 1} (meter/reading m)))
    (is (= {:meter/status :measured :meter/value 1} (meter/attempts m))
        "a cached observation never reaches the overlay at all")))
