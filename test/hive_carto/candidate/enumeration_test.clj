(ns hive-carto.candidate.enumeration-test
  "Cold proofs for the enumeration adapters.

   Every observation is keyed by the world the transition departs from, so the
   stub observer RECORDS its basis argument: an adapter that reverted to the
   unbound 2-arity would be caught here rather than at depth 2 in production."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.action-source :as action-source]
            [hive-carto.candidate.enumeration :as enumeration]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.observe :as observe]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]))

(def ^:private a-patch
  (patch/carto-patch :patch/replace-form
                     {:qn "demo.monolith/a"
                      :new-body "(defn a [] :pure)"}))

(def ^:private source-world (fixtures/sealed-world "a"))
(def ^:private observed-world (fixtures/sealed-world "e"))

(def ^:private an-observation
  {:observation/world observed-world
   :observation/iso (r/ok {:isomorphic? true})
   :observation/behavior (r/ok {:behavior-equivalent? true
                                :unsamplable []
                                :samples-run 8})
   :observation/files []})

(defrecord StubObserver [seen observation]
  observe/IPatchObserver
  (observe-patch! [this patch]
    (observe/observe-patch! this patch nil))
  (observe-patch! [_ _patch basis]
    (swap! seen conj basis)
    (r/ok observation)))

(defrecord RefusingObserver [seen]
  observe/IPatchObserver
  (observe-patch! [this patch]
    (observe/observe-patch! this patch nil))
  (observe-patch! [_ _patch basis]
    (swap! seen conj basis)
    (r/err :observe/observation-failed {:reason :test})))

(defn- request-for
  ([patch] (request-for patch source-world))
  ([patch departure]
   (cond-> {:request/plan {:patch patch}
            :request/move {:move/id "move-1"
                           :move/action {:adt/type :Action
                                         :adt/variant :action/make-pure
                                         :qn "demo.monolith/a"}}}
     (some? departure) (assoc :request/source-world departure))))

;;; ---------------------------------------------------------------------------
;;; The basis is DERIVED from the request
;;; ---------------------------------------------------------------------------

(deftest every-enumeration-adapter-observes-under-the-departure-world
  (let [seen (atom [])
        observer (->StubObserver seen an-observation)
        request (request-for a-patch)
        evidence (action-source/evidence-for-leaf
                  (enumeration/->ObservedPatchEvidenceSource observer)
                  request a-patch)
        target (action-source/observed-target
                (enumeration/->ObservedTargetWorldSource observer)
                request a-patch)
        behavior (action-source/verify-transition
                  (enumeration/->ObservedBehaviorVerifier observer) request)]
    (is (r/ok? evidence) (pr-str evidence))
    (is (r/ok? target) (pr-str target))
    (is (some? behavior))
    (is (= 3 (count @seen)) "all three adapters observed")
    (is (= [(:world/hash source-world)] (distinct @seen))
        "and every one of them derived the SAME departure world hash")
    (is (not-any? nil? @seen)
        "nobody fell back to the unbound basis")))

(deftest an-unbound-request-is-never-observed
  (let [seen (atom [])
        observer (->StubObserver seen an-observation)
        request (request-for a-patch nil)
        evidence (action-source/evidence-for-leaf
                  (enumeration/->ObservedPatchEvidenceSource observer)
                  request a-patch)
        target (action-source/observed-target
                (enumeration/->ObservedTargetWorldSource observer)
                request a-patch)
        behavior (action-source/verify-transition
                  (enumeration/->ObservedBehaviorVerifier observer) request)]
    (is (= :enumeration/unbound-observation-basis (:error evidence)))
    (is (= :enumeration/unbound-observation-basis (:error target)))
    (is (nil? behavior) "AA classifies nil as an abstention, never agreement")
    (is (empty? @seen)
        "the observer was not called at all — nothing was sealed from nothing")))

(deftest the-observation-basis-has-exactly-one-definition
  (is (= (:world/hash source-world) (observe/world-basis source-world)))
  (is (nil? (observe/world-basis {})))
  (is (nil? (observe/world-basis nil)))
  (is (nil? (observe/world-basis {:world/hash ""}))
      "a blank hash is not a bound basis")
  (is (= (:world/hash source-world)
         (enumeration/request-basis (request-for a-patch))))
  (is (nil? (enumeration/request-basis (request-for a-patch nil)))))

;;; ---------------------------------------------------------------------------
;;; The adapters themselves
;;; ---------------------------------------------------------------------------

(deftest a-context-request-carries-the-verb-and-only-the-fields-present
  (let [action {:adt/type :Action
                :adt/variant :action/move-form
                :qn "demo.monolith/moved"
                :to-file "src/demo/target.clj"}
        request (enumeration/context-request action "demo")]
    (is (= :action/move-form (:verb request)))
    (is (= "demo.monolith/moved" (:qn request)))
    (is (= "src/demo/target.clj" (:to-file request)))
    (testing "absent action fields never appear as nil context facts"
      (is (not (contains? request :new-name)))
      (is (not (contains? request :boundary-ns))))))

(deftest evidence-declares-that-the-iso-verdict-is-patch-wide
  (let [iso (r/ok {:isomorphic? true})
        digest (world/sha256 a-patch)
        evidence (enumeration/leaf-evidence iso digest)]
    (is (= iso (:iso evidence)))
    (is (= :patch (get-in evidence [:evidence :iso/scope])))
    (is (= digest (get-in evidence [:evidence :iso/patch-digest])))))

(deftest every-leaf-of-one-patch-carries-the-same-observed-verdict
  (let [seen (atom [])
        source (enumeration/->ObservedPatchEvidenceSource
                (->StubObserver seen an-observation))
        request (request-for a-patch)
        results (mapv #(action-source/evidence-for-leaf source request %)
                      (patch/flatten-patch a-patch))]
    (is (seq results))
    (is (every? r/ok? results))
    (is (apply = results))
    (is (= (world/sha256 a-patch)
           (get-in (first results) [:ok :evidence :iso/patch-digest])))))

(deftest a-refused-observation-never-becomes-evidence-or-a-target
  (let [seen (atom [])
        observer (->RefusingObserver seen)
        evidence (action-source/evidence-for-leaf
                  (enumeration/->ObservedPatchEvidenceSource observer)
                  (request-for a-patch) a-patch)
        target (action-source/observed-target
                (enumeration/->ObservedTargetWorldSource observer)
                (request-for a-patch) a-patch)]
    (is (= :observe/observation-failed (:error evidence)))
    (is (= :observe/observation-failed (:error target)))
    (is (= [(:world/hash source-world)] (distinct @seen))
        "it was asked under the right basis; the territory refused")))

(deftest a-plan-without-a-patch-has-neither-evidence-nor-a-target-world
  (let [seen (atom [])
        observer (->StubObserver seen an-observation)
        request {:request/plan {}
                 :request/source-world source-world
                 :request/move {:move/id "m"}}]
    (is (= :enumeration/plan-without-patch
           (:error (action-source/evidence-for-leaf
                    (enumeration/->ObservedPatchEvidenceSource observer)
                    request nil))))
    (is (= :enumeration/plan-without-patch
           (:error (action-source/observed-target
                    (enumeration/->ObservedTargetWorldSource observer)
                    request nil))))
    (is (empty? @seen))))

(deftest a-target-world-is-observed-and-never-supplied
  (let [seen (atom [])
        result (action-source/observed-target
                (enumeration/->ObservedTargetWorldSource
                 (->StubObserver seen an-observation))
                (request-for a-patch) a-patch)]
    (is (r/ok? result))
    (is (= observed-world (:ok result))
        "the world comes out of the observation, not out of the request")))

(deftest a-non-action-move-is-refused-by-the-context-resolver
  (let [resolver (enumeration/->CartoActionContextResolver "enumeration-test")
        result (action-source/resolve-action-context
                resolver {} {:move/action {:not :an-action}})]
    (is (r/err? result))
    (is (= :enumeration/invalid-proposal-action (:error result)))))

(deftest the-abstaining-verifier-abstains-rather-than-passing
  (is (nil? (action-source/verify-transition
             (enumeration/->AbstainingBehaviorVerifier) {}))))

(deftest enumeration-ports-satisfy-every-enumeration-port
  (let [ports (enumeration/enumeration-ports
               "enumeration-test" (->StubObserver (atom []) an-observation))]
    (is (satisfies? action-source/IActionContextResolver
                    (:context-resolver ports)))
    (is (satisfies? action-source/IPatchEvidenceSource
                    (:patch-evidence-source ports)))
    (is (satisfies? action-source/IBehaviorVerifier
                    (:behavior-verifier ports)))
    (is (satisfies? action-source/ITargetWorldSource
                    (:target-world-source ports))
        "the target world source is a PORT, not an injected closure")))
