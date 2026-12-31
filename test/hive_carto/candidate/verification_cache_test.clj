(ns hive-carto.candidate.verification-cache-test
  "The verify stage reads the observation certification already paid for.

   One observer is shared between the two stages, exactly as
   composition/preview-ports wires it. For a one-edge path, `path-patch` is the
   edge's own patch by identity, so a verify stage that observed under a
   different basis would be a guaranteed cache MISS — and the meter would say
   so."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.meter :as meter]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.candidate.overlay :as overlay]
            [hive-carto.candidate.preview :as preview]
            [hive-carto.candidate.verification :as verification]
            [hive-dsl.result :as r]))

(def ^:private source-world (fixtures/sealed-world "a"))
(def ^:private target-world (fixtures/sealed-world "b"))

(def ^:private edge-patch
  (patch/carto-patch :patch/replace-form
                     {:qn "demo.monolith/a"
                      :new-body "(defn a [] :pure)"}))

(defrecord StubOverlay [world]
  overlay/ICandidateOverlay
  (run-overlay [_ _request _body-fn]
    (r/ok {:overlay/receipt (overlay/receipt {:files []
                                              :ops-total 1
                                              :ops-applied 1
                                              :rollback-ok? true
                                              :materialized? true})
           :overlay/value {:observation/world world
                           :observation/iso (r/ok {:isomorphic? true})
                           :observation/behavior nil
                           :observation/files []}})))

(defn- metered-observer
  [m]
  (observe/->OverlayPatchObserver
   "verification-cache-test" "/nonexistent"
   (:ok (meter/metered-overlay (->StubOverlay target-world) m))
   (atom {})))

(defn- one-edge-path
  [source]
  {:path/id (apply str (repeat 64 "1"))
   :path/source source
   :path/target target-world
   :path/edges [{:edge/id (apply str (repeat 64 "2"))
                 :edge/patch edge-patch
                 :edge/action {:adt/type :Action
                               :adt/variant :action/make-pure
                               :qn "demo.monolith/a"}}]
   :path/value {:preview/partition-id "layout-1"}})

(defn- verify!
  "Drive the REAL verifier. The ladder and re-measurement legs are irrelevant
   here and may refuse; the observation happens before either of them, and the
   meter is what this test reads."
  [verifier path]
  (r/rescue :threw
            (preview/verify-path
             verifier
             {:preview/config {}
              :preview/evaluations []
              :preview/selected-path path})))

(deftest a-one-edge-path-is-the-edge-patch-itself
  (is (= edge-patch (verification/path-patch (one-edge-path source-world)))
      "so the verify stage asks for a digest certification already observed"))

(deftest the-verify-stage-reads-the-observation-certification-wrote
  (let [m (meter/atom-meter)
        observer (metered-observer m)
        basis (:world/hash source-world)
        certified (observe/observe-patch! observer edge-patch basis)
        before (meter/reading m)
        verifier (verification/->LadderPreviewVerifier
                  "verification-cache-test" observer
                  (constantly {:nodes #{} :edges #{}}))]
    (is (r/ok? certified) (pr-str certified))
    (is (= {:meter/status :measured :meter/value 1} before)
        "certification paid exactly one seal")
    (verify! verifier (one-edge-path source-world))
    (is (= before (meter/reading m))
        "the verify stage cost NOTHING — it read the certified observation")
    (testing "CONTROL: the unbound basis really is a different key"
      (observe/observe-patch! observer edge-patch nil)
      (is (= {:meter/status :measured :meter/value 2} (meter/reading m))
          "so a verifier on the 2-arity would have paid a second seal"))))

(deftest a-path-with-no-departure-world-is-refused-rather-than-observed
  (let [m (meter/atom-meter)
        observer (metered-observer m)
        verifier (verification/->LadderPreviewVerifier
                  "verification-cache-test" observer
                  (constantly {:nodes #{} :edges #{}}))
        result (verify! verifier (one-edge-path (dissoc source-world
                                                        :world/hash)))]
    (is (= :verification/unbound-observation-basis (:error result)))
    (is (= {:meter/status :measured :meter/value 0} (meter/reading m))
        "nothing was materialized on the way to the refusal")))
