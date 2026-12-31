(ns hive-carto.candidate.action-source-test
  "Enumeration is world-free and costs nothing; certification observes and is
   counted.

   Every metered assertion below drives the REAL finding provider — the form
   that used to invoke the materializing target-world closure — so a predictor
   that started observing would be caught here rather than in production."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.action-source :as source]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.meter :as meter]
            [hive-carto.candidate.move :as move]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.candidate.overlay :as overlay]
            [hive-dsl.result :as r]))

(def source-world (fixtures/sealed-world "a"))
(def target-b (fixtures/sealed-world "b"))
(def target-c (fixtures/sealed-world "c"))

(def ^:private a-patch
  (patch/carto-patch :patch/replace-form
                     {:qn "demo/f" :new-body "(defn f [] 1)"}))

;;; ---------------------------------------------------------------------------
;;; The overlay is the effect boundary — the only thing stubbed
;;; ---------------------------------------------------------------------------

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
  "A REAL OverlayPatchObserver whose overlay is metered — so anything that
   observes through it is counted, wherever it is called from."
  [m]
  (observe/->OverlayPatchObserver
   "action-source-test" "/nonexistent"
   (:ok (meter/metered-overlay (->StubOverlay target-b) m))
   (atom {})))

;;; ---------------------------------------------------------------------------
;;; Real findings, real rules, real predictors
;;; ---------------------------------------------------------------------------

(defn- pure-finding [qn] {:finding/kind :purity/impure :finding/qn qn})

(def ^:private rename-rules
  {:test/rename (fn [f]
                  (r/ok {:adt/type :Action
                         :adt/variant :action/rename-symbol
                         :qn (:finding/qn f)
                         :new-name "g"}))})

(defn- rename-finding [qn] {:finding/kind :test/rename :finding/qn qn})

(defn- abstaining-predictor
  ([] (abstaining-predictor []))
  ([ks]
   (:ok (source/fn-move-predictor
         "abstaining" (fn [_] (move/abstaining-delta "abstaining" ks))))))

(defn- counting-predictor
  [calls]
  (:ok (source/fn-move-predictor
        "counting"
        (fn [_]
          (swap! calls inc)
          (move/abstaining-delta "counting" [])))))

(defn- cost-predictor
  "Estimates :migration-cost for the qns it knows and abstains for the rest."
  [cost-of]
  (:ok (source/fn-move-predictor
        "cost"
        (fn [action]
          (if-let [c (get cost-of (:qn action))]
            (move/predicted-delta
             "cost" {:migration-cost (move/estimated c :static-plan)} #{})
            (move/abstaining-delta "cost" [:migration-cost]))))))

(defn- finding-provider
  ([id findings predictor]
   (finding-provider id findings predictor source/default-finding-rules 128))
  ([id findings predictor rules max-generated]
   (source/finding-action-provider id findings rules predictor max-generated)))

(defn- moves-from
  [providers opts]
  (let [reg (source/provider-registry providers)]
    (if (r/err? reg)
      reg
      (source/enumerate-moves
       (merge {:registry (:ok reg)
               :source-world source-world
               :max-moves 16}
              opts)))))

(defn- move-qns
  [moves]
  (mapv #(get-in % [:move/action :qn]) moves))

;;; ---------------------------------------------------------------------------
;;; Criteria 1 and 3 — through the REAL generator
;;; ---------------------------------------------------------------------------

(deftest generating-moves-through-the-real-provider-materializes-nothing
  (let [m (meter/atom-meter)
        findings (mapv #(pure-finding (str "demo/f" %)) (range 6))
        result (moves-from [(finding-provider "carto-findings" findings
                                              (abstaining-predictor))]
                           {:materialization-meter m})]
    (is (r/ok? result) (pr-str result))
    (is (= 6 (count (:moves/selected (:ok result))))
        "six findings were lowered and scored")
    (is (= {:meter/status :measured :meter/value 0}
           (:moves/materializations (:ok result)))
        "finding-provider-batch cost zero materialize/restore cycles")
    (is (= {:meter/status :measured :meter/value 0} (meter/reading m))
        "and the meter itself agrees, not just the report")
    (testing "every generated move is world-free"
      (is (every? move/world-free? (:moves/selected (:ok result)))))))

(deftest a-predictor-that-observes-through-the-real-provider-makes-enumeration-refuse
  (testing "the exact regression the card exists to prevent, on the exact path"
    (let [m (meter/atom-meter)
          observer (metered-observer m)
          observing (:ok (source/fn-move-predictor
                          "observing"
                          (fn [_]
                            (observe/observe-patch!
                             observer a-patch (:world/hash source-world))
                            (move/abstaining-delta "observing" []))))
          result (moves-from
                  [(finding-provider "carto-findings"
                                     [(pure-finding "demo/f")] observing)]
                  {:materialization-meter m})]
      (is (r/err? result)
          "an observing predictor may not pass as free enumeration")
      (is (= :action-source/enumeration-materialized (:error result))))))

(deftest an-unwired-meter-cannot-report-a-measured-zero
  (let [result (moves-from
                [(finding-provider "carto-findings"
                                   [(pure-finding "demo/f")]
                                   (abstaining-predictor))]
                {})]
    (is (r/err? result)
        "no meter means no proof of zero, so the report is inadmissible")
    (is (= :action-source/invalid-move-enumeration (:error result)))))

(defspec enumeration-cost-is-independent-of-branching-factor 60
  (prop/for-all [n (gen/choose 1 12)]
    (let [m (meter/atom-meter)
          findings (mapv #(pure-finding (str "demo/b" %)) (range n))
          result (moves-from [(finding-provider "carto-findings" findings
                                                (abstaining-predictor))]
                             {:max-moves 128 :materialization-meter m})]
      (and (r/ok? result)
           (= n (count (:moves/selected (:ok result))))
           (= {:meter/status :measured :meter/value 0}
              (:moves/materializations (:ok result)))))))

;;; ---------------------------------------------------------------------------
;;; Generation is bounded independently of certification
;;; ---------------------------------------------------------------------------

(deftest generation-is-bounded-independently-of-the-certification-budget
  (let [calls (atom 0)
        m (meter/atom-meter)
        findings (mapv #(pure-finding (str "demo/g" %)) (range 10))
        report (:ok (moves-from
                     [(finding-provider "carto-findings" findings
                                        (counting-predictor calls)
                                        source/default-finding-rules 3)]
                     {:max-moves 128 :materialization-meter m}))]
    (is (= 3 @calls)
        "only three findings were lowered and planned — the sweep is bounded")
    (is (= 3 (count (:moves/selected report))))
    (is (= 7 (count (filterv
                     #(= :action-source/finding-generation-exhausted
                         (:rejection/error %))
                     (:moves/rejected report))))
        "the seven never generated are reported, never silently absent")
    (is (true? (get-in report [:moves/truncations :truncation/generation?])))
    (is (false? (get-in report [:moves/truncations :truncation/budget?]))
        "the certification budget was never reached")
    (is (true? (:moves/truncated? report)))))

;;; ---------------------------------------------------------------------------
;;; An abstention is unknown, never worse
;;; ---------------------------------------------------------------------------

(deftest an-abstaining-move-is-never-displaced-by-a-scored-one
  (let [scored (mapv #(pure-finding (str "demo/s" %)) (range 4))
        silent (mapv #(pure-finding (str "demo/x" %)) (range 2))
        costs (into {} (map-indexed
                        (fn [i f] [(:finding/qn f) (inc i)]) scored))
        m (meter/atom-meter)
        report (:ok (moves-from
                     [(finding-provider "carto-findings"
                                        (into scored silent)
                                        (cost-predictor costs))]
                     {:objective-keys [:migration-cost]
                      :max-moves 2
                      :materialization-meter m}))
        selected (set (move-qns (:moves/selected report)))
        budget-rejections (filterv
                           #(= :action-source/move-budget-exhausted
                               (:rejection/error %))
                           (:moves/rejected report))]
    (is (contains? selected "demo/x0"))
    (is (contains? selected "demo/x1")
        "an abstaining move is UNKNOWN on the axis, not worse than a score")
    (is (= 4 (count (:moves/selected report)))
        "two ranked survivors plus both reserved abstentions")
    (is (= 2 (count budget-rejections)))
    (is (empty? (filterv #(= :action-source/unpredictable-move-budget
                             (:rejection/error %))
                         (:moves/rejected report)))
        "nothing was dropped for being unpredictable")
    (is (= {:truncation/generation? false
            :truncation/budget? true
            :truncation/unpredicted? false}
           (:moves/truncations report)))))

(deftest abstaining-moves-are-dropped-only-by-their-own-named-budget
  (let [silent (mapv #(pure-finding (str "demo/x" %)) (range 3))
        m (meter/atom-meter)
        report (:ok (moves-from
                     [(finding-provider "carto-findings" silent
                                        (cost-predictor {}))]
                     {:objective-keys [:migration-cost]
                      :max-moves 8
                      :max-unpredicted-moves 1
                      :materialization-meter m}))
        refusals (filterv #(= :action-source/unpredictable-move-budget
                              (:rejection/error %))
                          (:moves/rejected report))]
    (is (= 1 (count (:moves/selected report))))
    (is (= 2 (count refusals)))
    (is (every? #(= :prediction-abstained
                    (get-in % [:rejection/detail :reason]))
                refusals)
        "the refusal names abstention as the cause, never cost")
    (is (true? (get-in report [:moves/truncations :truncation/unpredicted?])))
    (is (false? (get-in report [:moves/truncations :truncation/budget?])))))

;;; ---------------------------------------------------------------------------
;;; Ranking is the predicted delta, not the digest
;;; ---------------------------------------------------------------------------

(deftest ranking-uses-the-predicted-delta-not-the-move-hash
  (let [qns ["demo/r1" "demo/r2" "demo/r3"]
        findings (mapv pure-finding qns)
        hash-order (move-qns
                    (:moves/selected
                     (:ok (moves-from
                           [(finding-provider "carto-findings" findings
                                              (abstaining-predictor))]
                           {:materialization-meter (meter/atom-meter)}))))
        ;; costs assigned in exactly the REVERSE of the digest order, so the
        ;; two orders are constructed to disagree rather than hoped to.
        costs (zipmap hash-order (range (count hash-order) 0 -1))
        report (:ok (moves-from
                     [(finding-provider "carto-findings" findings
                                        (cost-predictor costs))]
                     {:objective-keys [:migration-cost]
                      :materialization-meter (meter/atom-meter)}))]
    (is (= 3 (count hash-order)))
    (is (= (vec (reverse hash-order)) (move-qns (:moves/selected report)))
        "ranking follows the predicted delta, never the move digest")
    (is (= [:migration-cost] (:moves/objective-keys report)))))

(deftest derived-objective-keys-are-reported-and-empty-means-nothing-predicted
  (let [findings (mapv #(pure-finding (str "demo/d" %)) (range 3))
        derived (:ok (moves-from
                      [(finding-provider
                        "carto-findings" findings
                        (cost-predictor
                         (zipmap (map :finding/qn findings) (range))))]
                      {:materialization-meter (meter/atom-meter)}))
        silent (:ok (moves-from
                     [(finding-provider "carto-findings" findings
                                        (abstaining-predictor))]
                     {:materialization-meter (meter/atom-meter)}))
        ;; the SAME findings, offered in the opposite order
        reoffered (:ok (moves-from
                        [(finding-provider "carto-findings"
                                           (vec (rseq findings))
                                           (abstaining-predictor))]
                        {:materialization-meter (meter/atom-meter)}))]
    (is (= [:migration-cost] (:moves/objective-keys derived))
        "with no keys supplied, the keys the moves ESTIMATED are the basis")
    (is (= [] (:moves/objective-keys silent))
        "nothing predicted is reported as nothing, not implied")
    (testing "with no basis the order is provider then id, exactly as before"
      (is (= 3 (count (:moves/selected silent))))
      (is (= (vec (sort-by (juxt :move/provider :move/id)
                           (:moves/selected silent)))
             (:moves/selected silent))
          "the fallback key is the digest, so this is deliberately NOT qn order")
      (is (= (mapv :move/id (:moves/selected silent))
             (mapv :move/id (:moves/selected reoffered)))
          "and it is a function of the moves alone, not of the order the
           provider happened to offer them"))))

(deftest the-no-basis-fallback-ranks-by-provider-before-id
  (let [zed (mapv #(pure-finding (str "demo/z" %)) (range 3))
        ace (mapv #(pure-finding (str "demo/a" %)) (range 3))
        report (:ok (moves-from
                     [(finding-provider "zz-provider" zed
                                        (abstaining-predictor))
                      (finding-provider "aa-provider" ace
                                        (abstaining-predictor))]
                     {:materialization-meter (meter/atom-meter)}))
        providers (mapv :move/provider (:moves/selected report))]
    (is (= 6 (count providers)))
    (is (= (concat (repeat 3 "aa-provider") (repeat 3 "zz-provider"))
           providers)
        "provider is the FIRST key: every move of one provider precedes the
         other, whatever their digests")
    (is (= (vec (sort-by (juxt :move/provider :move/id)
                         (:moves/selected report)))
           (:moves/selected report))
        "and the digest breaks the tie inside a provider")))

;;; ---------------------------------------------------------------------------
;;; Certification — admission is unchanged, and it is what costs
;;; ---------------------------------------------------------------------------

(defn- default-context
  [_source-world mv]
  (let [action (:move/action mv)
        qn (:qn action)]
    (case (:adt/variant action)
      :action/make-pure
      (r/ok {:source {qn "(defn f [] (io!) 1)"}
             :proposed {qn "(defn f [] 1)"}})

      :action/rename-symbol
      (r/ok {:source {qn "(defn f [] 1)"}
             :lowered
             {qn {:adt/type :CartoPatch
                  :adt/variant :patch/replace-form
                  :qn qn
                  :new-body "(defn renamed [] 1)"}}})

      (r/err :test/unsupported-action {:action action}))))

(defn- proven-evidence [_request _leaf]
  (r/ok {:iso (r/ok {:isomorphic? true})}))

(defn- counting-target-source
  "Stands in for the overlay observation: one materialization per target."
  [m world]
  (source/->FnTargetWorldSource
   (fn [_request _patch]
     (meter/record-materialization! m)
     (r/ok world))))

(defn- enumerate*
  ([providers] (enumerate* providers {}))
  ([providers {:keys [context-fn evidence-fn behavior-fn target-source
                      required-tier max-proposals objective-keys
                      materialization-meter]
               :or {context-fn default-context
                    evidence-fn proven-evidence
                    behavior-fn (constantly nil)
                    required-tier :structural
                    max-proposals 16
                    objective-keys []}}]
   (let [reg (source/provider-registry providers)
         m (or materialization-meter (meter/atom-meter))]
     (if (r/err? reg)
       reg
       (source/enumerate-applicable
        {:registry (:ok reg)
         :source-world source-world
         :context-resolver (source/->FnActionContextResolver context-fn)
         :evidence-source (source/->FnPatchEvidenceSource evidence-fn)
         :behavior-verifier (source/->FnBehaviorVerifier behavior-fn)
         :target-world-source (or target-source
                                  (counting-target-source m target-b))
         :materialization-meter m
         :objective-keys objective-keys
         :required-tier required-tier
         :max-proposals max-proposals})))))

(deftest make-pure-admits-and-the-edge-carries-two-observed-worlds
  (let [m (meter/atom-meter)
        result (enumerate* [(finding-provider "pure" [(pure-finding "demo/f")]
                                              (abstaining-predictor))]
                           {:materialization-meter m})
        report (:ok result)]
    (is (r/ok? result) (pr-str result))
    (is (= 1 (count (:enumeration/accepted report))))
    (is (empty? (:enumeration/rejected report)))
    (is (= :not-required
           (get-in report [:enumeration/accepted 0 :edge/behavior :verdict])))
    (testing "criterion 2 — the edge is sealed from observation on both sides"
      (is (= (:world/hash source-world)
             (get-in report [:enumeration/accepted 0
                             :edge/source :world/hash])))
      (is (= (:world/hash target-b)
             (get-in report [:enumeration/accepted 0
                             :edge/target :world/hash]))))
    (testing "criterion 3 — the two spans are reported separately"
      (is (= {:meter/status :measured :meter/value 0}
             (:enumeration/moves-materializations report)))
      (is (= {:meter/status :measured :meter/value 1}
             (:enumeration/certified-materializations report))))))

(deftest behavior-required-action-loudly-abstains
  (let [report (:ok (enumerate*
                     [(finding-provider "rename" [(rename-finding "demo/f")]
                                        (abstaining-predictor)
                                        rename-rules 128)]))
        rejection (first (:enumeration/rejected report))]
    (is (empty? (:enumeration/accepted report)))
    (is (= :admission (:rejection/stage rejection)))
    (is (= :certified-action/behavior-abstain (:rejection/error rejection)))))

(deftest context-tier-and-certificate-failures-stay-typed
  (let [providers [(finding-provider "pure" [(pure-finding "demo/f")]
                                     (abstaining-predictor))]
        context-report
        (:ok (enumerate* providers
                         {:context-fn (fn [_ _]
                                        (r/err :context/unavailable
                                               {:reason :offline}))}))
        tier-report (:ok (enumerate* providers {:required-tier :typed}))
        refuted-report
        (:ok (enumerate* providers
                         {:evidence-fn (fn [_ _]
                                         (r/ok {:iso (r/ok
                                                      {:isomorphic? false})}))}))]
    (is (= [:context :context/unavailable]
           ((juxt :rejection/stage :rejection/error)
            (first (:enumeration/rejected context-report)))))
    (is (= [:admission :certified-action/tier-shortfall]
           ((juxt :rejection/stage :rejection/error)
            (first (:enumeration/rejected tier-report)))))
    (is (= [:admission :certified-action/certificate-refuted]
           ((juxt :rejection/stage :rejection/error)
            (first (:enumeration/rejected refuted-report)))))))

(deftest an-unobservable-target-is-a-typed-refusal-never-a-guess
  (let [report (:ok (enumerate*
                     [(finding-provider "pure" [(pure-finding "demo/f")]
                                        (abstaining-predictor))]
                     {:target-source
                      (source/->FnTargetWorldSource
                       (fn [_ _]
                         (r/err :observe/observation-failed
                                {:reason :test})))}))
        rejection (first (:enumeration/rejected report))]
    (is (empty? (:enumeration/accepted report)))
    (is (= :target (:rejection/stage rejection)))
    (is (= :observe/observation-failed (:rejection/error rejection)))))

;;; ---------------------------------------------------------------------------
;;; Determinism, budget and configuration
;;; ---------------------------------------------------------------------------

(deftest provider-order-does-not-change-enumeration
  (let [a-provider (finding-provider "a-provider" [(pure-finding "demo/a")]
                                     (abstaining-predictor))
        z-provider (finding-provider "z-provider" [(pure-finding "demo/z")]
                                     (abstaining-predictor))
        forward (enumerate* [a-provider z-provider])
        reversed (enumerate* [z-provider a-provider])
        changed (enumerate* [(finding-provider "a-provider"
                                               [(pure-finding "demo/changed")]
                                               (abstaining-predictor))
                             z-provider])]
    (is (= forward reversed))
    (is (= ["a-provider" "z-provider"]
           (mapv :move/provider (get-in forward [:ok :enumeration/moves]))))
    (is (not= (get-in forward [:ok :enumeration/registry-hash])
              (get-in changed [:ok :enumeration/registry-hash])))))

(deftest the-move-budget-is-paid-before-any-observation
  (let [m (meter/atom-meter)
        report (:ok (enumerate*
                     [(finding-provider "z-provider" [(pure-finding "demo/z")]
                                        (abstaining-predictor))
                      (finding-provider "a-provider" [(pure-finding "demo/a")]
                                        (abstaining-predictor))]
                     {:max-proposals 1 :materialization-meter m}))]
    (is (true? (:enumeration/truncated? report)))
    (is (= ["a-provider"] (mapv :move/provider (:enumeration/moves report))))
    (is (= :action-source/move-budget-exhausted
           (:rejection/error (first (:enumeration/rejected report)))))
    (is (= {:meter/status :measured :meter/value 1}
           (:enumeration/certified-materializations report))
        "the truncated move never paid for a materialization it cannot use")))

(deftest provider-boundary-refuses-non-results-and-duplicate-ids
  (let [bad (source/->FnActionProvider "bad" (constantly :not-a-result))
        report (:ok (enumerate* [bad]))]
    (is (= :action-source/non-result-provider
           (:rejection/error (first (:enumeration/rejected report))))))
  (is (= :action-source/duplicate-provider-id
         (:error (source/provider-registry
                  [(finding-provider "same" [] (abstaining-predictor))
                   (finding-provider "same" [] (abstaining-predictor))])))))

(deftest a-missing-target-world-source-is-a-configuration-refusal
  (let [reg (:ok (source/provider-registry
                  [(finding-provider "pure" [] (abstaining-predictor))]))
        result (source/enumerate-applicable
                {:registry reg
                 :source-world source-world
                 :context-resolver (source/->FnActionContextResolver
                                    default-context)
                 :evidence-source (source/->FnPatchEvidenceSource
                                   proven-evidence)
                 :behavior-verifier (source/->FnBehaviorVerifier
                                     (constantly nil))
                 :materialization-meter (meter/atom-meter)})]
    (is (r/err? result))
    (is (= :action-source/invalid-target-world-source (:error result)))))

(deftest a-stale-source-world-is-refused-before-anything-is-generated
  (let [m (meter/atom-meter)
        result (moves-from
                [(finding-provider "pure" [(pure-finding "demo/f")]
                                   (abstaining-predictor))]
                {:source-world (assoc source-world
                                      :world/hash (apply str (repeat 64 "f")))
                 :materialization-meter m})]
    (is (r/err? result))
    (is (= :action-source/invalid-source-world (:error result)))
    (is (= {:meter/status :measured :meter/value 0} (meter/reading m)))))
