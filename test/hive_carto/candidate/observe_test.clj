(ns hive-carto.candidate.observe-test
  "Cold proofs for territory observation."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read :as carto]
            [hive-carto.artisan.carto.read.verify-iso :as verify-iso]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.candidate.production :as production]
            [hive-carto.candidate.overlay :as overlay]
            [hive-carto.carto-editing.behavior-iso :as biso]
            [hive-dsl.result :as r]))

(def ^:private a-patch
  (patch/concat-patch
   (patch/carto-patch :patch/insert-form
                      {:file "src/demo/target.clj"
                       :body "(defn moved [] :moved)"
                       :after nil})
   (patch/carto-patch :patch/delete-form
                      {:qn "demo.monolith/moved"})))

(def ^:private other-patch
  (patch/carto-patch :patch/replace-form
                     {:qn "demo.monolith/a" :new-body "(defn a [] :pure)"}))

(def ^:private clean-receipt
  (overlay/receipt {:files []
                    :ops-total 1
                    :ops-applied 1
                    :rollback-ok? true
                    :materialized? true}))

(defrecord CountingOverlay [calls worlds]
  overlay/ICandidateOverlay
  (run-overlay [_ _request _body-fn]
    (let [n (dec (swap! calls inc))]
      (r/ok {:overlay/receipt clean-receipt
             ;; the shape OverlayPatchObserver actually assoc's a receipt onto
             :overlay/value {:observation/world (nth worlds
                                                     (mod n (count worlds)))
                             :observation/iso (r/ok {:isomorphic? true})
                             :observation/behavior nil
                             :observation/files []}}))))

(defrecord RefusingOverlay []
  overlay/ICandidateOverlay
  (run-overlay [_ _request _body-fn]
    (r/err :overlay/materialization-failed {:reason :test})))

(defrecord ExecutingOverlay [files]
  overlay/ICandidateOverlay
  (run-overlay [_ _request body-fn]
    (let [body-result (body-fn {:overlay/files files})]
      (if (r/ok? body-result)
        (r/ok {:overlay/receipt clean-receipt
               :overlay/value (:ok body-result)})
        body-result))))

(defn- observer
  [overlay-port]
  (observe/->OverlayPatchObserver "observe-test" "/nonexistent"
                                  overlay-port (atom {})))

(deftest anchor-qns-cover-every-named-form
  (is (= #{"demo.monolith/moved"} (observe/patch-anchor-qns a-patch)))
  (is (empty? (observe/patch-anchor-qns patch/empty-patch))))

(deftest move-behavior-anchors-are-callers-not-the-moved-qn
  (let [requests (atom [])]
    (with-redefs [carto/carto-callers
                  (fn [request]
                    (swap! requests conj request)
                    [{:qn "demo.api/caller"}
                     {:qn "demo.monolith/moved"}])]
      (is (= #{"demo.api/caller"}
             (observe/behavior-anchor-qns "scope-a" a-patch)))
      (is (= [{:qn "demo.monolith/moved" :scope "scope-a"}]
             @requests)))
    (testing "a blind caller index abstains instead of sampling the dead name"
      (with-redefs [carto/carto-callers
                    (fn [_] (throw (ex-info "index unavailable" {})))]
        (is (empty? (observe/behavior-anchor-qns "scope-a" a-patch)))))
    (testing "ordinary edits still sample their named qn"
      (with-redefs [carto/carto-callers
                    (fn [_] (throw (ex-info "must not query" {})))]
        (is (= #{"demo.monolith/a"}
               (observe/behavior-anchor-qns "scope-a" other-patch)))))))

(deftest observer-keeps-structural-anchor-but-samples-the-stable-caller
  (let [caller "demo.api/caller"
        snapshot-qns (atom nil)
        iso-args (atom nil)
        behavior-args (atom nil)
        restored-qns (atom nil)
        world (fixtures/sealed-world "caller-world")
        port (observer (->ExecutingOverlay ["source.clj"]))]
    (with-redefs [carto/carto-callers (fn [_] [{:qn caller}])
                  biso/snapshot-bindings
                  (fn [qns]
                    (reset! snapshot-qns qns)
                    {caller identity})
                  verify-iso/verify-isomorphism
                  (fn [args]
                    (reset! iso-args args)
                    (r/ok {:isomorphic? true}))
                  observe/behavior-verdict
                  (fn [scope anchors pre-bindings files]
                    (reset! behavior-args
                            [scope anchors pre-bindings files])
                    (r/ok {:behavior-equivalent? true
                           :samples-run 1
                           :unsamplable []}))
                  observe/observe-state! (fn [& _] (r/ok {:state :observed}))
                  observe/state->world (fn [& _] (r/ok world))
                  observe/reconform! (fn [& _] nil)
                  observe/restore-var-image!
                  (fn [_files qns] (reset! restored-qns qns))]
      (let [result (observe/observe-patch! port a-patch "base-callers")]
        (is (r/ok? result) (pr-str result))
        (is (= [caller] @snapshot-qns))
        (is (= #{"demo.monolith/moved"} (:anchor-qns @iso-args)))
        (is (= ["observe-test" #{caller} {caller identity} ["source.clj"]]
               @behavior-args))
        (is (= #{caller}
               (get-in result [:ok :observation/behavior-anchors])))
        (is (= #{"demo.monolith/moved"} @restored-qns)
            "registry restoration remains tied to changed forms")))))

(deftest one-lineage-binds-every-snapshot-of-a-world
  (is (= "hive-carto@main" (observe/lineage "hive-carto" "main")))
  (testing "an absent branch is named, never nil"
    (is (= "hive-carto@detached" (observe/lineage "hive-carto" nil)))))

(deftest a-metric-is-rebound-to-the-world-it-is-claimed-of
  (let [target (fixtures/sealed-world "e")
        vector* {:cut-edges {:metric/value 3
                             :metric/status :measured
                             :metric/source {:snapshot/system :carto}}
                 :churn {:metric/value 1
                         :metric/status :measured
                         :metric/source {:snapshot/system :git}}}
        rebound (observe/rebind-metric-sources target vector*)]
    (is (= (:world/carto target) (get-in rebound [:cut-edges :metric/source])))
    (is (= (:world/source target) (get-in rebound [:churn :metric/source])))
    (testing "values survive the rebinding untouched"
      (is (= 3 (get-in rebound [:cut-edges :metric/value]))))))

(deftest an-observation-basis-is-a-world-hash-or-nothing
  (let [sealed (fixtures/sealed-world "a")]
    (is (= (:world/hash sealed) (observe/world-basis sealed)))
    (is (nil? (observe/world-basis nil)))
    (is (nil? (observe/world-basis {})))
    (is (nil? (observe/world-basis {:world/hash ""})))))

(deftest one-patch-is-materialized-once-per-basis-however-often-it-is-asked-for
  (let [calls (atom 0)
        world-e (fixtures/sealed-world "e")
        world-f (fixtures/sealed-world "f")
        port (observer (->CountingOverlay calls [world-e world-f]))
        first-result (observe/observe-patch! port a-patch "base-a")
        second-result (observe/observe-patch! port a-patch "base-a")]
    (is (r/ok? first-result) (pr-str first-result))
    (is (= world-e (:observation/world (:ok first-result)))
        "the cached value is a real observation, not a wrapper")
    (is (= first-result second-result))
    (is (= 1 @calls) "the second ask reads the cache, it does not re-apply")
    (testing "a DIFFERENT departure world is a different observation"
      (let [from-b (observe/observe-patch! port a-patch "base-b")]
        (is (r/ok? from-b))
        (is (= world-f (:observation/world (:ok from-b))))
        (is (= 2 @calls))))
    (testing "a different patch under a known basis is also a new observation"
      (is (r/ok? (observe/observe-patch! port other-patch "base-a")))
      (is (= 3 @calls)))))

(deftest a-refused-overlay-is-an-explicit-observation-failure
  (let [result (observe/observe-patch! (observer (->RefusingOverlay))
                                       a-patch "base-a")]
    (is (r/err? result))
    (is (= :observe/observation-failed (:error result)))
    (is (= "base-a" (:basis result))
        "the refusal names the departure world it was asked under")))

(deftest an-unobservable-repository-never-yields-a-world
  (let [result (observe/observe-state! "observe-test" "/nonexistent" [])]
    (is (r/err? result))
    (is (= :observe/source-unobservable (:error result)))))

(defn- observable-source [_]
  {:rev "abc" :branch "main" :as-of "t" :tree "tr" :dirty? false})

(deftest a-degraded-scan-refuses-observation-like-the-reprojector
  (testing "observe-carto :warnings (a degraded, e.g. 0-edge, scan) refuses with
            :observe/carto-degraded — observe-state! must not seal a WorldRef
            over an index the scan never fully rebuilt, mirroring the reprojector"
    (with-redefs [production/observe-source  observable-source
                  production/observe-carto   (fn [_ _] {:outcome {} :digest "d"
                                                        :errors [] :warnings ["degraded: 0 edges"]})
                  production/observe-aa-head (fn [] {:id "aa" :timestamp 0})]
      (let [result (observe/observe-state! "observe-test" "/repo" ["src/a.clj"])]
        (is (r/err? result))
        (is (= :observe/carto-degraded (:error result)))
        (is (= ["degraded: 0 edges"] (:warnings result)))))))

(deftest a-clean-scan-still-observes
  (testing "no warnings + no errors → observation succeeds; the degraded guard
            does not block a healthy scan"
    (with-redefs [production/observe-source  observable-source
                  production/observe-carto   (fn [_ _] {:outcome {} :digest "d"
                                                        :errors [] :warnings []})
                  production/observe-aa-head (fn [] {:id "aa" :timestamp 0})]
      (let [result (observe/observe-state! "observe-test" "/repo" ["src/a.clj"])]
        (is (r/ok? result))
        (is (= "d" (get-in result [:ok :carto :digest])))))))

(deftest an-overlay-decorator-that-is-not-an-overlay-is-refused
  (is (= :observe/invalid-overlay-decorator
         (:error (observe/overlay-patch-observer
                  "observe-test" "/nonexistent" (constantly :not-an-overlay)))))
  (testing "and the default decorator is the identity, so the 2-arity still works"
    (let [result (observe/overlay-patch-observer "observe-test" "/nonexistent")]
      (is (r/ok? result))
      (is (satisfies? overlay/ICandidateOverlay
                      (:overlay-port (:ok result)))))))
