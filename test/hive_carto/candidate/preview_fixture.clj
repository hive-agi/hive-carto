(ns hive-carto.candidate.preview-fixture
  "Deterministic, cold, one-namespace candidate-preview fixture."
  (:require [clojure.edn :as edn]
            [hive-carto.candidate.action-source :as action-source]
            [hive-carto.candidate.certified-action :as certified]
            [hive-carto.candidate.fixtures :as fixtures]
            [hive-carto.candidate.hydration :as hydration]
            [hive-carto.candidate.partition-carto :as partition-carto]
            [hive-carto.candidate.preview :as preview]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r]
            [hive-carto.candidate.partition :as partition]
            [hive-carto.candidate.projection :as projection]
            [hive-carto.candidate.chaining :as chaining] 
 [hive-carto.candidate.move :as move] 
 [hive-carto.candidate.enumeration :as enumeration] 
 [hive-carto.candidate.overlay :as overlay] 
 [hive-carto.candidate.observe :as observe] 
 [hive-carto.candidate.meter :as meter]))

(def qns
  (mapv #(str "demo.monolith/" %)
        ["a" "b" "c" "d" "e" "f" "g" "h"]))

(def graph
  {:nodes (set qns)
   :edges #{["demo.monolith/a" "demo.monolith/b"]
            ["demo.monolith/b" "demo.monolith/c"]
            ["demo.monolith/c" "demo.monolith/a"]
            ["demo.monolith/c" "demo.monolith/d"]
            ["demo.monolith/d" "demo.monolith/e"]
            ["demo.monolith/e" "demo.monolith/f"]
            ["demo.monolith/f" "demo.monolith/d"]
            ["demo.monolith/f" "demo.monolith/g"]
            ["demo.monolith/g" "demo.monolith/h"]}})

(def baseline
  (zipmap qns (repeat :base)))

(def seed-layouts
  [(zipmap qns [:ab :ab :cd :cd :ef :ef :gh :gh])
   (zipmap qns [:abc :abc :abc :def :def :def :gh2 :gh2])
   (zipmap qns [:abcd :abcd :abcd :abcd :ef2 :ef2 :gh3 :gh3])])

(def source-world (fixtures/sealed-world "a"))
(def intermediate-worlds
  (mapv fixtures/sealed-world ["b" "c" "d"]))
(def target-worlds
  (mapv fixtures/sealed-world ["e" "f" "0"]))

(def owner-labels
  #{:base :ab :cd :ef :gh :abc :def :gh2 :abcd :ef2 :gh3})

(def contract-density-rows
  "What the monolith can say for itself, one row per form. Caller counts come
   from the fixture graph's in-degree, so the queue is reproducible. Only `a`
   carries a declared contract; every other form is uncontracted, and the
   fixture STIPULATES a dry-run verdict for each so both density components
   measure rather than abstain."
  (let [caller-counts (frequencies (map second (:edges graph)))]
    (mapv (fn [qn]
            (let [declared? (= "demo.monolith/a" qn)]
              {:density/qn qn
               :density/file "src/demo/monolith.clj"
               :density/provenance (if declared? :declared :none)
               :density/caller-count (get caller-counts qn 0)
               :density/inferable? (when-not declared?
                                     (not= "demo.monolith/h" qn))}))
          qns)))

(def evidence
  {:baseline-transitive-reach 21
   :transitive-reach 13
   :owner-of (zipmap qns (repeat :team))
   :owner-for-partition (zipmap owner-labels (repeat :team))
   :churn-of (zipmap qns (mapv double (range 1 9)))
   :contract-density-rows contract-density-rows
   :evidence/world-hash (:world/hash source-world)
   :evidence/carto-hash
   (get-in source-world [:world/carto :snapshot/hash])
   :evidence/source-hash
   (get-in source-world [:world/source :snapshot/hash])})

(def config
  {:preview/partition-options
   {:clusterer-configs []
    :seed-layouts seed-layouts
    :min-alternatives 3
    :max-candidates 4
    :max-actions-per-candidate 16
    :projection {:source-ns "demo.monolith"
                 :source-file "src/demo/monolith.clj"}}
   :preview/objective-options
   {:evidence-hash (world/sha256 evidence)}
   :preview/evidence evidence
   :preview/search-options
   {:objective-keys [:transitive-reach]
    :beam-width 8
    :max-depth 4
    :max-explored 16
    :max-results 8
    :max-path-length 4
    :max-migration-cost 64}
   :preview/required-tier :structural
   :preview/max-proposals 16
   :preview/min-candidates 3})

(def goal
  {:preview/world source-world
   :preview/hit
   {:qn "demo.monolith/a"
    :content "(defn a [] :vector-proposal)"
    :projection/basis-hash (:world/basis-hash source-world)}
   :preview/graph graph
   :preview/baseline baseline})

(def proven-structural
  {:tier :structural
   :verdict :proven
   :obligations #{}
   :anchors #{"demo.monolith/a"}
   :evidence {:fixture :candidate-preview}})

(def layout-candidates
  "The same candidates the preview will generate, computed here so the fixture
   can propose the moves those layouts actually call for."
  (:partition/candidates
   (:ok (partition/generate graph baseline
                            (:preview/partition-options config)))))

(def layout-moves
  "Non-baseline candidates paired with the move actions their projection calls
   for, in a deterministic order."
  (into []
        (comp (remove :partition/baseline?)
              (map (fn [candidate]
                     [candidate
                      (vec (get-in candidate [:partition/projection
                                              :projection/actions]))])))
        layout-candidates))

(defn- move-context
  "Territory facts a pure move lowering needs. The fixture supplies them
   directly; nothing here touches a filesystem. The form carries no requires,
   so every spec set is empty and the transfer plan is trivially resolved.

   Two facts are what make the move INVERTIBLE, and both are easy to omit:
   `:move/to-ns`, because `:to-file` is a PATH and the inverse must name the qn
   it would delete; and `:file-of`, because undoing the source delete means
   re-inserting the body into the file it came from."
  [action]
  (let [qn (:qn action)
        to-file (:to-file action)
        short-name (subs qn (inc (.indexOf ^String qn "/")))
        to-ns (str "demo.partition." short-name)
        body (str "(defn " short-name " [] :moved)")]
    {:source {qn body}
     :proposed {qn body}
     :file-of {qn "src/demo/monolith.clj"}
     :move/to-ns to-ns
     :move/target {:status :existing
                   :ns to-ns
                   :file to-file}
     :move/requirements {:status :resolved
                         :all #{}
                         :source-specs []
                         :target-specs []
                         :present-specs []
                         :add-specs []
                         :conflicts []}}))

(defn- action
  "The first move the layout at `idx` calls for."
  [idx]
  (first (second (nth layout-moves idx)))) 

(def ^:private fixture-findings
  "One `:architecture/move` finding per layout, in the shape production emits.
   Distinct findings, so the moves they lower to have distinct `:move/id`s by
   construction — there is no id map left to collide."
  (mapv (fn [idx]
          (let [a (action idx)]
            {:finding/kind :architecture/move
             :finding/qn (:qn a)
             :finding/to-file (:to-file a)}))
        (range (min 3 (count layout-moves)))))

(def fixture-shape
  "Dimensions that threshold tests deliberately pin. Keep this public so a
   fixture change fails at the coupling boundary instead of silently changing
   what a hard-coded preview threshold means."
  {:finding-count (count fixture-findings)})

 (def ^:private fixture-predictor
  "A constant estimate, so ranking is by the predicted delta and ties break on
   :move/id — deterministic without pretending the fixture can measure."
  (:ok (action-source/fn-move-predictor
        "preview-fixture"
        (fn [_action]
          (move/predicted-delta
           "preview-fixture"
           {:migration-cost (move/estimated 1 :static-plan)}
           #{}))))) 

 (defrecord FixtureOverlay [worlds assigned]
  overlay/ICandidateOverlay
  (run-overlay [_ {:overlay/keys [patch]} _body-fn]
    (let [digest (world/sha256 patch)
          by-digest
          (swap! assigned
                 (fn [m]
                   (if (contains? m digest)
                     m
                     (assoc m digest
                            (nth worlds (mod (count m) (count worlds)))))))]
      (r/ok {:overlay/receipt (overlay/receipt {:files []
                                                :ops-total 1
                                                :ops-applied 1
                                                :rollback-ok? true
                                                :materialized? true})
             :overlay/value
             {:observation/world (get by-digest digest)
              :observation/iso (r/ok {:isomorphic? true})
              ;; The fixture STIPULATES that the oracle ran and found
              ;; equivalence. A move requires behaviour preservation, so a cold
              ;; fixture that abstained could never exercise admission at all.
              :observation/behavior (r/ok {:behavior-equivalent? true
                                           :unsamplable []
                                           :samples-run 8})
              :observation/files []}})))) 

 (defn- fixture-observer
  "A REAL observer whose materialization port is REALLY metered. Only the
   disk-writing overlay itself is cold."
  [materialization-meter]
  (observe/->OverlayPatchObserver
   "hive-carto-preview-fixture" "/nonexistent"
   (:ok (meter/metered-overlay (->FixtureOverlay intermediate-worlds (atom {}))
                               materialization-meter))
   (atom {})))

(defn- provider
  "The REAL finding adapter, so a preview run exercises move generation rather
   than a model of it."
  []
  (action-source/finding-action-provider
   "preview-fixture" fixture-findings fixture-predictor))

(defn- action-registry
  []
  (:ok (action-source/provider-registry [(provider)])))

(defn- source-store
  []
  (hydration/->FnExactSourceStore
   (fn [source-ref qn]
     (r/ok
      (hydration/exact-source
       source-ref qn "(defn a [] :authoritative)")))))

(defn- context-resolver
  "The one enumeration port the cold fixture must stand in for: the production
   resolver reads the live Carto projection. Everything else on the observation
   lane is the real adapter."
  []
  (action-source/->FnActionContextResolver
   (fn [_ move-value]
     (r/ok (move-context (:move/action move-value))))))

(defn- evidence-source
  []
  (action-source/->FnPatchEvidenceSource
   (fn [_ _]
     (r/ok {:iso (r/ok {:isomorphic? true})}))))

(defn- behavior-verifier
  "The fixture STIPULATES that the oracle ran and found equivalence. A move
   requires behaviour preservation, so a cold fixture that abstained could
   never exercise admission at all. Nothing here is evidence about real code."
  []
  (action-source/->FnBehaviorVerifier
   (fn [& _]
     (r/ok {:behavior-equivalent? true
            :unsamplable []
            :samples-run 8}))))

(defn- certified-edge
  [source target action]
  (:ok
   (certified/admit
    {:plan-result
     (r/ok
      {:action action
       :law {:ok? true :violations [] :blocking []}
       :patch {:adt/type :CartoPatch
               :adt/variant :patch/delete-form
               :qn (:qn action)
               :with-schemas? false}
       :patch-status :compiled
       :consequence {:executable? true
                     :op-count 1
                     :files-touched #{"src/demo/monolith.clj"}}
       :reversible? true})
     :certificate proven-structural
     :behavior {:verdict :verified :required? true}
     :required-tier :structural
     :source-world source
     :target-world target})))

(defn- layout-index
  [partition-id]
  (first (keep-indexed (fn [idx [candidate _]]
                         (when (= partition-id (:partition/id candidate)) idx))
                       layout-moves)))

(defn- next-edge-source
  "Supplies the SECOND move the bound layout calls for, departing from the
   world the path already reached. The cold fixture stands in for the
   prefix-materialized enumeration a live run would perform."
  []
  (:ok
   (chaining/fn-next-edge-source
    (fn [path]
      (let [partition-id (get-in path [:path/value :preview/partition-id])
            idx (layout-index partition-id)
            actions (when idx (second (nth layout-moves idx)))
            acted (into #{}
                        (map #(get-in % [:edge/action :qn]))
                        (:path/edges path))
            remaining (remove #(contains? acted (:qn %)) actions)]
        (if (or (nil? idx)
                (empty? remaining)
                (> (count (:path/edges path)) 1))
          (r/ok [])
          (r/ok [(certified-edge
                  (:path/target path)
                  (nth target-worlds (mod idx (count target-worlds)))
                  (first remaining))])))))))

(defn- path-projector
  "The REAL projector, so the cold fixture exercises production's layout
   binding and path chaining rather than a model of them."
  []
  (projection/->EnumeratedPathProjector (next-edge-source)))

(defn- evidence-for
  [target]
  [{:evidence/rung :build
    :evidence/status :verified
    :evidence/world-basis-hash (:world/basis-hash target)
    :evidence/source (:world/source target)}
   {:evidence/rung :contracts
    :evidence/status :verified
    :evidence/world-basis-hash (:world/basis-hash target)
    :evidence/source (:world/carto target)}
   {:evidence/rung :tests
    :evidence/status :verified
    :evidence/world-basis-hash (:world/basis-hash target)
    :evidence/source (:world/action-algebra target)}])

(defn- reprojection
  [target]
  {:reprojection/world-basis-hash (:world/basis-hash target)
   :reprojection/source-hash
   (get-in target [:world/source :snapshot/hash])
   :reprojection/carto-hash
   (get-in target [:world/carto :snapshot/hash])
   :reprojection/status :complete})

(defn- continuous?
  [edges]
  (every?
   (fn [[left right]]
     (= (get-in left [:edge/target :world/hash])
        (get-in right [:edge/source :world/hash])))
   (partition 2 1 edges)))

(defn- verification
  [mode overlay trace]
  (preview/->FnPreviewVerifier
   (fn [{:preview/keys [selected-path]}]
     (let [before @overlay
           edges (:path/edges selected-path)
           edge-ids (mapv :edge/id edges)
           persisted (pr-str edges)]
       (reset! overlay
               {:overlay/status :materialized
                :overlay/path-id (:path/id selected-path)})
       (swap! trace conj [:materialize (:path/id selected-path)])
       (try
         (if (= :overlay-failure mode)
           (r/err :overlay/materialization-failed
                  {:path-id (:path/id selected-path)})
           (let [reloaded (edn/read-string persisted)
                 reloaded-ids (mapv :edge/id reloaded)
                 reverse-ids (vec (reverse reloaded-ids))
                 target (:path/target selected-path)
                 path-status
                 (case mode
                   :path-refuted :refuted
                   :path-abstain :abstain
                   :verified)
                 goal-status
                 (if (= :goal-refuted mode)
                   :refuted
                   :verified)]
             (swap! trace into
                    [[:persist edge-ids]
                     [:reload reloaded-ids]
                     [:compose (continuous? reloaded)]
                     [:verify path-status goal-status]
                     [:undo reverse-ids]])
             (r/ok
              {:verification/reprojection (reprojection target)
               :verification/evidence (evidence-for target)
               :verification/actual (:path/objectives selected-path)
               :verification/path-status path-status
               :verification/goal-status goal-status
               :verification/detail
               {:overlay/materialized? true
                :overlay/persisted-count (count edges)
                :overlay/reloaded? (= edge-ids reloaded-ids)
                :overlay/composed? (continuous? reloaded)
                :overlay/undo-order reverse-ids
                :overlay/litter? false}})))
         (finally
           (reset! overlay before)
           (swap! trace conj [:discard (:path/id selected-path)])))))))

(defrecord FixtureSeamOracle []
  partition-carto/IPartitionSeamOracle
  (analyze-seam [_ request]
    (r/ok
     {:qns (:qns request)
      :internal #{}
      :outbound #{}
      :inbound #{}
      :min-cut {:weight 0}})))

(defrecord FixtureSplitPreviewer []
  partition-carto/ISplitRecipePreviewer
  (preview-split [_ request]
    (r/ok
     {:dry-run true
      :request-hash (world/sha256 request)
      :patches (mapv
                (fn [entry]
                  {:target-ns (:target-ns entry)
                   :source-qns (vec (sort (:source-qns entry)))})
                (:partition request))})))

(defn carto-ports
  []
  {:seam-oracle (->FixtureSeamOracle)
   :split-previewer (->FixtureSplitPreviewer)})

(defn fixture
  ([]
   (fixture :verified))
  ([mode]
   (let [overlay-state (atom {:overlay/status :clean})
         trace (atom [])
         materialization-meter (meter/atom-meter)
         observer (fixture-observer materialization-meter)]
     {:goal goal
      :config config
      :overlay overlay-state
      :trace trace
      :meter materialization-meter
      :observer observer
      :ports
      (merge
       ;; the REAL evidence source, behaviour verifier and target world source
       (enumeration/enumeration-ports "hive-carto-preview-fixture" observer)
       {:source-store (source-store)
        :action-registry (action-registry)
        ;; overrides the index-backed resolver only
        :context-resolver (context-resolver)
        :materialization-meter materialization-meter
        :objective-keys [:migration-cost]
        :max-moves 16
        :path-projector (path-projector)
        :preview-verifier (verification mode overlay-state trace)
        :observer observer
        :scope "hive-carto-preview-fixture"
        :partition-carto-ports (carto-ports)})})))
