(ns hive-carto.candidate.preview-test
  "The preview FSM: which ports it demands, whose budget wins, and what one
   whole preview costs.

   Everything here runs the REAL `preview/preview` over the real fixture port
   set, whose observation lane is a real OverlayPatchObserver over a real
   MeteredOverlay — so the materialization counts below are measured, not
   modelled."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.meter :as meter]
            [hive-carto.candidate.preview :as preview]
            [hive-carto.candidate.preview-fixture :as pf]
            [hive-dsl.result :as r]))

(defn- run
  [{:keys [ports-fn config-fn]
    :or {ports-fn identity config-fn identity}}]
  (let [{:keys [goal config ports meter]} (pf/fixture)]
    {:result (preview/preview (ports-fn ports) goal (config-fn config))
     :meter meter}))

(defn- budget-shape
  [proposal-budget]
  (let [{:keys [result]}
        (run {:config-fn #(assoc % :preview/max-proposals proposal-budget)})
        report (:ok result)]
    {:result (if (r/ok? result) :ok (:error result))
     :moves (some-> report :preview/enumeration :enumeration/moves count)
     :candidates (some-> report :preview/candidates count)}))

(defn- declared-density-by-partition
  "partition-id -> the :contract-density/declared value each layout was scored
   at, read off a finished preview report."
  [report]
  (into {}
        (map (juxt #(get-in % [:preview/layout :partition/id])
                   #(get-in % [:preview/evaluation
                               :objective/vector
                               :contract-density/declared
                               :metric/value])))
        (:preview/evaluations report)))

(defn- evidence-for-layout
  "Per-layout evidence: one form earns a DECLARED contract for each distinct
   partition the layout proposes, so a layout's own partition decides the
   density it is scored at."
  [layout]
  (let [n (count (distinct (vals (:partition/layout layout))))]
    (assoc pf/evidence :contract-density-rows
           (into []
                 (map-indexed (fn [i row]
                                (cond-> row
                                  (< i n) (assoc :density/provenance :declared))))
                 pf/contract-density-rows))))

(deftest a-layout-is-scored-against-its-own-evidence-when-a-provider-says-so
  (testing "with no provider wired, every layout shares the one declared envelope"
    (let [{:keys [result]} (run {})
          by-id (declared-density-by-partition (:ok result))]
      (is (r/ok? result) (pr-str result))
      (is (seq by-id))
      (is (every? number? (vals by-id))
          "the shared envelope is observed, so no layout abstains")
      (is (= 1 (count (distinct (vals by-id))))
          "one evidence map can only ever produce one density figure")))
  (testing "a wired provider gives each layout the evidence its partition earns"
    (let [{:keys [result]}
          (run {:ports-fn #(assoc % :evidence-fn evidence-for-layout)})
          by-id (declared-density-by-partition (:ok result))]
      (is (r/ok? result) (pr-str result))
      (is (every? number? (vals by-id))
          "per-layout evidence is bound to its own hash, so nothing abstains")
      (is (< 1 (count (distinct (vals by-id))))
          "the layouts disagree — exactly what one shared envelope hid")))
  (testing "a provider that throws falls back to the shared evidence, not to nothing"
    (let [{:keys [result]}
          (run {:ports-fn #(assoc % :evidence-fn
                                  (fn [_] (throw (ex-info "no evidence" {}))))})
          by-id (declared-density-by-partition (:ok result))]
      (is (r/ok? result) (pr-str result))
      (is (= 1 (count (distinct (vals by-id))))))))

(deftest preview-budget-thresholds-name-the-fixture-shape-they-assume
  (let [actual
        {:fixture pf/fixture-shape
         :by-proposal-budget
         (into (sorted-map)
               (map (fn [budget] [budget (budget-shape budget)]))
               [1 2 3])}
        expected
        {:fixture {:finding-count 3}
         :by-proposal-budget
         {1 {:result :ok :moves 1 :candidates 4}
          2 {:result :ok :moves 2 :candidates 6}
          3 {:result :ok :moves 3 :candidates 6}}}]
    (is (= expected actual)
        (str "[PREVIEW-FIXTURE-COUPLING] preview budget thresholds assume "
             "3 findings and candidate counts 4/6/6 at budgets 1/2/3; "
             "update threshold tests deliberately when fixture shape changes. "
             "Actual: " (pr-str actual)))))

;;; ---------------------------------------------------------------------------
;;; Criteria 1 and 3 — measured on a whole preview
;;; ---------------------------------------------------------------------------

(deftest one-whole-preview-reports-what-it-materialized
  (let [{:keys [goal config ports meter]} (pf/fixture)
        before (meter/reading meter)
        result (preview/preview ports goal config)
        after (meter/reading meter)
        report (:ok result)
        enumeration (:preview/enumeration report)]
    (is (r/ok? result) (pr-str result))
    (is (= {:meter/status :measured :meter/value 0} before)
        "the span is read from a genuinely zeroed meter")
    (testing "criterion 1 — enumerating the candidate moves cost nothing"
      (is (= {:meter/status :measured :meter/value 0}
             (:enumeration/moves-materializations enumeration))))
    (testing "criterion 3 — the count is asserted, with a positive control"
      (is (= 3 (count (:enumeration/moves enumeration))))
      (is (= {:meter/status :measured :meter/value 3}
             (:enumeration/certified-materializations enumeration))
          "one seal per certified move, and not one before the budget")
      (is (= {:meter/status :measured :meter/value 3} after)
          "and the WHOLE preview cost exactly that — the verify stage added none"))
    (testing "criterion 2 — every admitted edge still names two observed worlds"
      (is (seq (:enumeration/accepted enumeration)))
      (is (every? #(and (some? (get-in % [:edge/source :world/hash]))
                        (some? (get-in % [:edge/target :world/hash]))
                        (not= (get-in % [:edge/source :world/hash])
                              (get-in % [:edge/target :world/hash])))
                  (:enumeration/accepted enumeration))))))

(deftest a-preview-with-no-meter-refuses-rather-than-abstaining
  (let [{:keys [result]} (run {:ports-fn #(dissoc % :materialization-meter)})]
    (is (r/err? result)
        "an unwired meter cannot stand in as proof of zero")
    (is (= :preview/enumeration-failed (:error result)))
    (is (= :action-source/invalid-move-enumeration
           (get-in result [:cause :error])))))

;;; ---------------------------------------------------------------------------
;;; The port set the FSM demands
;;; ---------------------------------------------------------------------------

(deftest a-half-wired-port-set-refuses-at-the-boundary
  (doseq [[label ports-fn expected]
          [[:target-world-source #(dissoc % :target-world-source)
            :preview/invalid-target-world-source]
           [:action-registry #(assoc % :action-registry :nope)
            :preview/invalid-action-registry]
           [:context-resolver #(dissoc % :context-resolver)
            :preview/invalid-context-resolver]
           [:patch-evidence-source #(dissoc % :patch-evidence-source)
            :preview/invalid-patch-evidence-source]
           [:behavior-verifier #(dissoc % :behavior-verifier)
            :preview/invalid-behavior-verifier]
           [:source-store #(dissoc % :source-store)
            :preview/invalid-source-store]
           [:path-projector #(dissoc % :path-projector)
            :preview/invalid-path-projector]
           [:preview-verifier #(dissoc % :preview-verifier)
            :preview/invalid-preview-verifier]]]
    (let [{:keys [result]} (run {:ports-fn ports-fn})]
      (is (r/err? result) (str label " must refuse"))
      (is (= expected (:error result))
          (str label " must name its own refusal")))))

;;; ---------------------------------------------------------------------------
;;; Whose budget wins
;;; ---------------------------------------------------------------------------

(deftest the-callers-budget-outranks-the-ports-default-in-both-directions
  (testing "a small port default does NOT shadow a larger declared budget"
    (let [{:keys [result]} (run {:ports-fn #(assoc % :max-moves 2)})
          report (:ok result)]
      (is (r/ok? result) (pr-str result))
      (is (= 3 (count (get-in report [:preview/enumeration
                                      :enumeration/moves])))
          "the fixture declares 16, so all three moves survive")
      (is (false? (get-in report [:preview/enumeration
                                  :enumeration/truncated?])))))
  (testing "a smaller DECLARED budget really does bind"
    (let [{:keys [result]} (run {:ports-fn #(assoc % :max-moves 16)
                                 :config-fn #(assoc % :preview/max-proposals 2)})
          enumeration (get-in (:ok result) [:preview/enumeration])]
      (is (r/ok? result) (pr-str result))
      (is (= 2 (count (:enumeration/moves enumeration)))
          "the caller declared two, so two are certified — not the port's 16")
      (is (true? (:enumeration/truncated? enumeration)))
      (is (= 1 (count (filterv #(= :action-source/move-budget-exhausted
                                   (:rejection/error %))
                               (:enumeration/rejected enumeration))))
          "and the third is refused BY NAME, never silently absent")))
  (testing "shrunk far enough, the declared budget starves the candidate floor"
    (let [{:keys [result]}
          (run {:ports-fn #(assoc % :max-moves 16)
                :config-fn #(assoc % :preview/max-proposals 1
                                   :preview/min-candidates 5)})]
      (is (r/err? result)
          "one certified move cannot reach the five candidates demanded")
      (is (= :preview/insufficient-pareto-candidates (:error result)))
      (is (= 5 (:required result)))
      (is (< (:actual result) 5)))
    (let [{:keys [result]}
          (run {:ports-fn #(assoc % :max-moves 16)
                :config-fn #(assoc % :preview/max-proposals 3
                                   :preview/min-candidates 5)})]
      (is (r/ok? result)
          "and the SAME floor is met once the declared budget is raised, so the
           refusal above is the budget's doing and not the floor's")))
  (testing "with nothing declared, the port default applies"
    (let [{:keys [result]}
          (run {:ports-fn #(assoc % :max-moves 1)
                :config-fn #(-> %
                                (dissoc :preview/max-proposals)
                                (assoc :preview/min-candidates 5))})]
      (is (r/err? result)
          "so the port is the DEFAULT, not dead configuration")
      (is (= :preview/insufficient-pareto-candidates (:error result))))
    (let [{:keys [result]}
          (run {:ports-fn #(assoc % :max-moves 16)
                :config-fn #(-> %
                                (dissoc :preview/max-proposals)
                                (assoc :preview/min-candidates 5))})]
      (is (r/ok? result)
          "and a port default wide enough to feed the floor refuses nothing"))))

(deftest the-ranking-basis-is-declared-and-reported
  (testing "the port supplies the default basis"
    (let [{:keys [result]} (run {})]
      (is (= [:migration-cost]
             (get-in (:ok result) [:preview/enumeration
                                   :enumeration/objective-keys])))))
  (testing "a config that declares objectives overrides the port"
    (let [{:keys [result]}
          (run {:config-fn #(assoc % :preview/objective-keys [:touched-files])})]
      (is (r/ok? result) (pr-str result))
      (is (= [:touched-files]
             (get-in (:ok result) [:preview/enumeration
                                   :enumeration/objective-keys]))
          "and the moves that cannot be scored on it are reserved, not dropped")
      (is (= 3 (count (get-in (:ok result) [:preview/enumeration
                                            :enumeration/moves])))))))

(deftest a-preview-refuses-a-config-it-does-not-understand
  (let [{:keys [result]} (run {:config-fn #(assoc % :preview/nonsense 1)})]
    (is (r/err? result))
    (is (= :preview/invalid-config (:error result)))))

(def ^:private blind-certificate
  "Schema-valid, and discharges nothing: the explicit bottom witness."
  {:tier :none :verdict :unknown :obligations #{} :anchors #{} :evidence {}})

(defn- blind-last-edge
  "Replace the certificate of a path's LAST edge; a single-edge path is left
   alone. `pareto/path-id` hashes edge IDs and never certificates, so the path
   stays hash-bound and keeps its exact place in the frontier."
  [path]
  (let [idx (dec (count (:path/edges path)))]
    (cond-> path
      (pos? idx)
      (assoc-in [:path/edges idx :edge/certificate] blind-certificate))))

(defn- blind-chain-projector
  "The REAL projector, with every EXPANDED edge's certificate replaced by one
   that discharges nothing. Only a path's FIRST edge is re-checked against the
   enumeration, so this is exactly the chain a per-edge gate cannot see."
  [inner]
  (preview/->FnPreviewPathProjector
   (fn [context]
     (let [projection (preview/project-paths inner context)]
       (if-not (r/ok? projection)
         projection
         (let [{:path-projection/keys [initial expand]} (:ok projection)]
           (r/ok {:path-projection/initial initial
                  :path-projection/expand
                  (fn [parent]
                    (let [batch (expand parent)]
                      (if-not (r/ok? batch)
                        batch
                        (r/ok (update (:ok batch) :expansion/accepted
                                      #(mapv blind-last-edge %))))))})))))))

(deftest the-report-carries-the-tier-the-whole-chain-composes-to
  (let [{:keys [result]} (run {})
        report (:ok result)
        witness (:preview/path-witness report)
        edges (get-in report [:preview/selected-path :path/edges])]
    (is (r/ok? result) (pr-str result))
    (is (< 1 (count edges))
        "the fixture selects a MULTI-edge chain — the case a per-edge gate misses")
    (testing "the witness composes the edges instead of only naming them"
      (is (= (count edges) (count (:path/edge-tiers witness))))
      (is (every? #{:structural} (:path/edge-tiers witness)))
      (is (= :structural (:path/composed-tier witness))
          "every fixture edge is proven at :structural, so the floor is too"))
    (testing "and that floor is what :path assurance was raised on"
      (is (= :structural (:preview/required-tier pf/config)))
      (is (= :verified (get-in report [:preview/assurance :path]))))
    (testing "the seal still binds exactly the identity its own schema declares"
      (is (= (select-keys witness [:path/source-world-hash
                                   :path/target-world-hash
                                   :path/edge-ids
                                   :path/status])
             (get-in report [:preview/seal :seal/path]))))))

(deftest a-chain-with-an-undischarged-edge-refuses-instead-of-sealing
  (let [{:keys [result]}
        (run {:ports-fn #(update % :path-projector blind-chain-projector)})]
    (is (r/err? result)
        "the FIRST edge is still certified, so a per-edge gate saw nothing wrong")
    (is (= :preview/path-tier-composition-shortfall (:error result))
        "the shortfall is refused by name, never folded into a seal")
    (testing "the refusal carries the evidence it refused on"
      (is (= :unknown (:path/composed-tier result))
          "a certificate that discharged nothing is the bottom, not its :tier")
      (is (= :structural (:path/required-tier result)))
      (is (some #{:unknown} (:path/edge-tiers result)))
      (is (some #{:structural} (:path/edge-tiers result))
          "the strong first edge is still reported — the floor is a composition,
           not a claim that every edge was blind"))
    (testing "nothing was sealed and no assurance was reported on the way out"
      (is (nil? (:preview/seal result)))
      (is (nil? (:preview/assurance result)))
      (is (nil? (:ok result))))))
