;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.action
  "codebase-map `action_*` verbs — the Action Algebra MCP surface.

   Folds the semantic-refactor algebra (plan/commit/undo) into the carto
   tool. The agent supplies intent + a proposed body; the substrate resolves
   the facts (`resolve-ctx`), runs the law/compile pipeline (`core/plan`),
   and returns consequence-as-data BEFORE commit.

   action_plan: resolve ctx → plan → cache the verdict as an opaque
   capability token (`verdict-cache`), return a small summary. The verdict
   (CartoPatch + inverse) never round-trips through the agent — `action_commit`
   redeems the `verdict-id` (verdict-handoff an earlier design decision)."
  (:require [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.core :as aac]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rc]
            [hive-carto.artisan.action-algebra.store :as astore]
            [hive-carto.artisan.action-algebra.undo :as aundo]
            [hive-carto.artisan.action-algebra.verdict-cache :as vc]
            [hive-carto.artisan.action-algebra.diff-preview :as dp]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.handlers.common :refer [text-result error-result]]
            [clojure.edn :as edn]
            [hive-carto.artisan.action-algebra.pipeline :as pipeline]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.artisan.action-algebra.derive :as derive]))

(def ^:private verb->variant
  {"make-pure"                   :action/make-pure
   "move-form"                   :action/move-form
   "extract-effect-to-boundary"  :action/extract-effect-to-boundary
   "rename-symbol"               :action/rename-symbol
   "inline-form"                 :action/inline-form
   "let-ok->fsm-pipeline"        :action/let-ok->fsm-pipeline
   "extract-stage"               :action/extract-stage
   "split-rebound-symbol"        :action/split-rebound-symbol
   "infer-coeffects-map"         :action/infer-coeffects-map
   "pipeline-stage-vector"       :action/pipeline-stage-vector
   "refactor-pipeline-red-green" :action/refactor-pipeline-red-green
   "install-contract"            :action/install-contract})

(defn- build-action
  "Construct the inert Action value from a verb variant + params.

   install-contract reads `:schema` (a malli `[:=> input output]` function
   schema, as data or EDN source text) and `:provenance` (a Provenance map, or
   a bare kind keyword/string). An unstated provenance is NEVER assumed to be
   :declared — it reads as the weakest kind."
  [variant qn {:keys [target-file boundary-ns boundary-fn effects new-name stage-name symbol
                      helper-name stage-prefix schema provenance]}]
  (cond-> {:adt/type :Action :adt/variant variant :qn qn}
    (= variant :action/move-form)
    (assoc :to-file target-file)

    (= variant :action/extract-effect-to-boundary)
    (assoc :effects (set effects) :boundary-ns boundary-ns :boundary-fn boundary-fn)

    (= variant :action/rename-symbol)
    (assoc :new-name new-name)

    (= variant :action/extract-stage)
    (assoc :stage-name stage-name)

    (= variant :action/split-rebound-symbol)
    (assoc :symbol (some-> symbol name) :helper-name helper-name)

    (= variant :action/pipeline-stage-vector)
    (assoc :stage-prefix stage-prefix)

    (= variant :action/install-contract)
    (assoc :schema (if (string? schema) (edn/read-string schema) schema)
           :provenance (cond
                         (map? provenance) provenance
                         (keyword? provenance) {:provenance/kind provenance}
                         (string? provenance) {:provenance/kind (keyword provenance)}
                         :else (contract/inferred-static "unstated")))))

(defn- preconditions-of
  "Plan-time content-hashes of the touched forms (from ctx :source). The
   compare-and-swap baseline `action_commit` re-checks before applying."
  [ctx]
  (into {} (map (fn [[qn body]] [qn (vc/hash-content body)])) (:source ctx)))

(defn- source-echo
  "Echo the touched form so a plan is self-contained (AAMCP-F1): the agent sees
   the current on-disk source (and its proposed rewrite, when supplied) without
   a separate read_form round-trip. Scoped to the primary qn — caller breadth
   is conveyed by the conformal :impact count, not by dumping every caller body."
  [qn ctx]
  (cond-> {:qn qn}
    (get-in ctx [:source qn])   (assoc :current  (get-in ctx [:source qn]))
    (get-in ctx [:proposed qn]) (assoc :proposed (get-in ctx [:proposed qn]))))

(defn- generated-artifacts
  [variant qn ctx params]
  (case variant
    :action/infer-coeffects-map
    (when-let [body (get-in ctx [:source qn])]
      (let [form (edn/read-string body)]
        {:coeffects-map (pipeline/coeffects-map-source form)}))

    :action/pipeline-stage-vector
    (when-let [stages (:stages params)]
      (let [stage-prefix (or (:stage-prefix params) "pipeline")
            normalized (mapv (fn [stage]
                               {:id (or (:id stage) (get stage "id"))
                                :fn (symbol (str (or (:fn stage) (get stage "fn"))))})
                             stages)]
        {:stage-vector (pipeline/pipeline-stage-vector-source stage-prefix normalized)}))

    nil))

(defn- patch-op-preview
  "Return one serializable CartoPatch op, retaining replacement text."
  [op]
  (cond-> {:op (some-> (:adt/variant op) name)}
    (:qn op)        (assoc :qn (:qn op))
    (:file op)      (assoc :file (:file op))
    (:body op)      (assoc :body (:body op))
    (:new-body op)  (assoc :new-body (:new-body op))
    (:ns op)        (assoc :ns (:ns op))
    (:as op)        (assoc :as (:as op))
    (:refer op)     (assoc :refer (:refer op))
    (:after op)     (assoc :after (:after op))
    (:before op)    (assoc :before (:before op))
    (:target-qn op) (assoc :target-qn (:target-qn op))
    (:names op)     (assoc :names (:names op))
    (:ns-form op)   (assoc :ns-form (:ns-form op))))

(defn- full-patch-preview
  "Return all planned atomic edits for review before commit."
  [p]
  (let [ops (patch/flatten-patch p)]
    {:summary       (patch/patch-summary p)
     :operations    (mapv patch-op-preview ops)
     :files-touched (vec (sort (patch/patch-files p)))}))

(defn- action-target
  "Return resolved move destination and dependency obligations."
  [v ctx]
  (let [action (:action v)
        qn     (:qn action)]
    (cond-> {:source-qn qn}
      (:to-file action)          (assoc :target-file (:to-file action))
      (:move/to-ns ctx)          (assoc :target-ns (:move/to-ns ctx))
      (seq (get-in ctx [:requires qn]))
      (assoc :requires (vec (sort (get-in ctx [:requires qn]))))
      (seq (get-in ctx [:effect-set qn]))
      (assoc :effects (vec (sort (get-in ctx [:effect-set qn])))))))

(defn- verdict-summary
  "Return a reviewable, JSON-clean action plan."
  [verdict-id v ctx verbosity]
  (let [d (:conformal-delta v)
        p (:patch v)]
    (cond->
     {:action_plan     "ok"
      :verdict-id      verdict-id
      :source          (source-echo (get-in v [:action :qn]) ctx)
      :target          (action-target v ctx)
      :law-ok?         (get-in v [:law :ok?])
      :law-blocking    (mapv #(name (:law/id %)) (get-in v [:law :blocking]))
      :law-violations  (mapv (fn [vio] {:id       (name (:law/id vio))
                                        :severity (:law/severity vio)
                                        :status   (:law/status vio)})
                             (get-in v [:law :violations]))
      :op-count        (get-in v [:consequence :op-count])
      :files-touched   (vec (get-in v [:consequence :files-touched]))
      :patch-preview   (full-patch-preview p)
      :diff-preview    (dp/derived-diff p ctx verbosity)
      :reversible?     (:reversible? v)
      :inverse-kind    (some-> (:inverse-kind v) name)
      :inverse-status  (let [is (:inverse-status v)]
                         (if (keyword? is) (name is) (str is)))
      :conformal       {:impact          (count (:impact d))
                        :stale-snippets  (count (:stale-snippets d))
                        :rescan-files    (vec (:rescan-files d))
                        :supersede-edges (count (:supersede-edges d))}
      :missing         (vec (:ctx/missing ctx))}
      (:move v) (assoc :move (:move v)))))

(defn- stage-cuts
  "The cuts an extract-stage request names: `cuts` when given, else the one
   cut at `cut-point` (and `cut-end`)."
  [{:keys [cuts cut-point cut-end]}]
  (let [cut (fn [m] (let [p (or (:cut-point m) (get m "cut-point"))
                          e (or (:cut-end m) (get m "cut-end"))]
                      (cond-> {:cut-point (some-> p vec)} e (assoc :cut-end e))))]
    (or (not-empty (mapv cut cuts))
        [(cut {:cut-point cut-point :cut-end cut-end})])))

(defn- lower-stage
  "Result of `ctx` carrying the extract-stage lowering of `qn` for the cuts of
   `params` (see `stage-cuts`): one stage inserted before `qn` per cut, then
   `qn` rewritten once. Answers {:stage-name (the first stage's) :stage-names
   :ctx}, or the derive refusal / :missing-stage-file."
  [ctx qn {:keys [stage-name] :as params}]
  (let [file (get-in ctx [:file-of qn])
        result (derive/extract-stages-bodies {:source (get-in ctx [:source qn])
                                             :cuts (stage-cuts params)
                                             :stage-name stage-name})]
    (cond
      (:error result) result
      (not file) {:error :missing-stage-file :message "cannot resolve the caller's source file"}
      :else
      (let [{:keys [stages proposed]} (:ok result)
            inserts (map #(patch/carto-patch :patch/insert-form
                                             {:file file :body (:helper-body %) :after nil :before qn})
                         stages)
            rewrite (patch/carto-patch :patch/replace-form {:qn qn :file file :new-body proposed})]
        (r/ok {:stage-name (:stage-name (first stages))
               :stage-names (mapv :stage-name stages)
               :ctx (-> ctx
                        (assoc-in [:proposed qn] proposed)
                        (assoc-in [:lowered qn] (apply patch/concat-patch (concat inserts [rewrite])))
                        (update :ctx/resolved (fnil into #{}) #{:proposed :lowered})
                        (update :ctx/missing (fnil disj #{}) :proposed :lowered))})))))

(defn- no-patch-result
  [variant qn ctx params v]
  (let [ps        (:patch-status v)
        need      (when (map? ps) (:need ps))
        generated (generated-artifacts variant qn ctx params)
        base      {:action_plan  "incomplete"
                   :reason       "no-patch"
                   :source       (source-echo qn ctx)
                   :patch-status (if (map? ps)
                                   (select-keys ps [:error :need :qn :recipe])
                                   (str ps))
                   :missing      (vec (:ctx/missing ctx))
                   :hint         (case need
                                   :caller-rewrites
                                   (str "the " (some-> (:recipe ps) name)
                                        " recipe produced no patch — the symbol may be "
                                        "unresolved, a no-op, or refused as unsafe (cross-ns / "
                                        "variadic / recursive / multi-arity / non-call reference "
                                        "for inline). Run carto "
                                        (some-> (:recipe ps) name)
                                        " directly to see the reason.")
                                   :generated-patch
                                   (str "supply :proposed or run the "
                                        (some-> (:recipe ps) name)
                                        " generator to provide :lowered"
                                        (when (= variant :action/extract-stage)
                                          "; or supply :cut-point"))
                                   :proposed-pure-body
                                   "supply :proposed — the rewritten (pure) form body"
                                   :boundary-body
                                   "supply :boundary-body — the hoisted form text + :boundary-ns (its namespace)"
                                   :source-body
                                   "move-form needs the current body; resolve-ctx should supply :source"
                                   "supply the verb-specific inputs")}]
    (text-result (cond-> base generated (assoc :generated generated)))))

(defn- planned-result
  [v ctx {:keys [scope allowed-new-edges verbosity cut-plan]} stage-names]
  (let [precond    (preconditions-of ctx)
        commit-ctx (cond-> {:file-of (:file-of ctx) :scope scope}
                     allowed-new-edges (assoc :allowed-new-edges allowed-new-edges))
        vid        (vc/put! v precond {:commit-ctx commit-ctx})]
    (text-result (cond-> (verdict-summary vid v ctx (some-> verbosity name))
                   allowed-new-edges (assoc :allowed-new-edges allowed-new-edges)
                   stage-names       (assoc :stage-names stage-names)
                   (map? cut-plan)   (assoc :cut-plan cut-plan)))))

(defn- resolved-plan-result
  [variant qn params resolved]
  (let [{:keys [cut-point cuts proposed]} params
        lowering (when (and (= variant :action/extract-stage) (nil? proposed)
                            (or (some? cut-point) (seq cuts)))
                   (lower-stage resolved qn params))
        {:keys [ctx stage-name stage-names] :or {ctx resolved}} (:ok lowering)
        plan-params (cond-> params stage-name (assoc :stage-name stage-name))
        verdict (when-not (r/err? lowering)
                  (aac/plan (build-action variant qn plan-params) ctx))
        v (:ok verdict)]
    (cond
      (r/err? lowering)
      (text-result {:action_plan "rejected" :reason (:error lowering)
                    :message (:message lowering)
                    :cut-point (if (contains? lowering :cut-point) (:cut-point lowering) cut-point)})

      (r/err? verdict)
      (text-result {:action_plan "rejected"
                    :reason      (:error verdict)
                    :blocking    (mapv #(name (:law/id %)) (:blocking verdict))
                    :missing     (vec (:ctx/missing ctx))})

      (nil? (:patch v)) (no-patch-result variant qn ctx params v)
      :else             (planned-result v ctx params stage-names))))

(defn handle-action-plan
  "Preview a semantic action without applying it. An extract-stage cut-point
   derives the proposal when :proposed is absent. :verbosity bounds :diff-preview.
   `:allowed-new-edges` on split-rebound-symbol declares the intentional
   thread-first call edge for a later commit."
  [{:keys [verb qn allowed-new-edges] :as params}]
  (let [variant (get verb->variant (some-> verb name))]
    (cond
      (nil? variant)
      (error-result (str "action_plan: unknown verb " (pr-str verb)
                         ". Pass :verb as one of " (vec (keys verb->variant))))

      (or (nil? qn) (not (string? qn)))
      (error-result "action_plan: qn (string) required; pass :qn, the qualified name ns/name of the form the verb acts on")

      (and (some? allowed-new-edges)
           (not (and (= variant :action/split-rebound-symbol)
                     (= [{:from qn :to "clojure.core/->"}] allowed-new-edges))))
      (error-result "action_plan: allowed-new-edges must name only the target's clojure.core/-> edge for split-rebound-symbol")

      :else
      (resolved-plan-result
       variant qn params
       (rc/resolve-ctx (-> (select-keys params [:qn :proposed :scope :new-name :boundary-ns
                                              :boundary-body :boundary-fn :stage-name
                                              :symbol :helper-name :stage-prefix])
                           (assoc :verb variant :to-file (:target-file params))))))))

;; =============================================================================
;; action_commit
;; =============================================================================

(defn- stale-preconditions
  "Qns whose current on-disk form differs from the plan-time hash — the
   compare-and-swap check. Empty when the verdict still matches the territory."
  [entry]
  (let [scope (get-in entry [:commit-ctx :scope])]
    (reduce (fn [acc [qn stored]]
              (let [cur (get (:source (rc/resolve-ctx {:qn qn :scope scope})) qn)]
                (if (= (vc/hash-content cur) stored) acc (conj acc qn))))
            []
            (:preconditions entry))))

(defn handle-action-commit
  "MCP `action_commit` — params: {:verdict-id}.

   Redeems a verdict-id: expired -> 'expired'; already consumed -> the prior
   commit-id (idempotent); territory drifted since plan -> 'stale' (refuse);
   else apply the patch + append an ActionCommit, mark consumed."
  [{:keys [verdict-id]}]
  (if-not (string? verdict-id)
    (error-result "action_commit: verdict-id (string) required; pass :verdict-id, the capability token action_plan answered")
    (let [entry (vc/fetch verdict-id)]
      (cond
        (nil? entry)
        (text-result {:action_commit "expired" :reason "verdict-expired"
                      :hint "verdict gone (TTL elapsed or never existed) — re-run action_plan"})

        (:consumed-commit-id entry)
        (text-result {:action_commit "already-committed"
                      :commit-id (:consumed-commit-id entry)})

        :else
        (let [drifted (stale-preconditions entry)]
          (if (seq drifted)
            (text-result {:action_commit "stale" :reason "verdict-stale"
                          :drifted (vec drifted)
                          :hint "form(s) changed since plan — re-run action_plan"})
            (let [result (commit/commit! (:verdict entry) (:commit-ctx entry))]
              (if (r/err? result)
                (text-result {:action_commit "failed"
                              :error  (:error result)
                              :detail (pr-str (dissoc result :error :ok))})
                (let [commit-id (get-in result [:ok :commit-id])]
                  (vc/consume! verdict-id commit-id)
                  (text-result {:action_commit "ok"
                                :commit-id   commit-id
                                :reversible? (boolean (or (get-in entry [:verdict :inverse-action])
                                                          (get-in entry [:verdict :inverse])))
                                :inverse-kind (some-> (get-in entry [:verdict :inverse-kind]) name)}))))))))))

;; =============================================================================
;; action_undo / action_log / action_head — traversal verbs
;; =============================================================================

(defn handle-action-undo
  "MCP `action_undo` — params: {:scope}. Undo the HEAD ActionCommit via its
   inverse patch (snapshot fallback), move HEAD to parent. An error keeps its
   keyword :error and names the next step under :hint."
  [{:keys [scope]}]
  (let [res (aundo/undo {:scope scope})]
    (if (r/err? res)
      (text-result {:action_undo "error"
                    :error  (:error res)
                    :hint   (if (= :nothing-to-undo (:error res))
                              (str "Nothing to undo: no ActionCommit is journaled at HEAD for "
                                   "this scope. Check :scope; action_log lists its commits.")
                              (str "The undo failed; read :detail, then retry, or use "
                                   "action_checkout with a commit id from action_log."))
                    :detail (pr-str (dissoc res :error :ok))})
      (let [v (:ok res)]
        (text-result {:action_undo "ok"
                      :undone (:undone v)
                      :head   (:head v)
                      :via    (some-> (:via v) name)})))))

(defn- commit->row
  [c]
  {:id        (:commit/id c)
   :parent    (:commit/parent-id c)
   :action    (some-> (get-in c [:commit/action :adt/variant]) name)
   :qn        (get-in c [:commit/action :qn])
   :applied?  (:commit/applied? c)
   :reverted? (:commit/reverted? c)})

(defn handle-action-log
  "MCP `action_log` — the durable ActionCommit DAG (compact)."
  [_params]
  (let [commits (astore/load-log)]
    (text-result {:action_log "ok"
                  :count   (count commits)
                  :head    (some-> (astore/head-commit) :commit/id)
                  :commits (mapv commit->row commits)})))

(defn handle-action-head
  "MCP `action_head` — current HEAD ActionCommit summary."
  [_params]
  (let [h (astore/head-commit)]
    (text-result {:action_head "ok"
                  :head (when h (commit->row h))})))

;; =============================================================================
;; action_redo_branches / action_redo_to / action_checkout — branch navigator
;; =============================================================================

(defn- candidate->row
  "JSON-clean projection of a `:redo-candidate` descriptor (alog/redo-candidates)."
  [c]
  {:id     (:commit/id c)
   :parent (:commit/parent-id c)
   :action (some-> (get-in c [:commit/action :adt/variant]) name)})

(defn handle-action-redo-branches
  "MCP `action_redo_branches` — params: {:scope}. List the reverted children of
   HEAD (the divergent redo options), newest first. Read-only navigator over the
   undo-tree; empty `:branches` means nothing to redo."
  [{:keys [scope]}]
  (let [res (aundo/redo-branches {:scope scope})]
    (if (r/err? res)
      (text-result {:action_redo_branches "error"
                    :error  (:error res)
                    :detail (pr-str (dissoc res :error :ok))})
      (let [v (:ok res)]
        (text-result {:action_redo_branches "ok"
                      :head     (:head v)
                      :branches (mapv candidate->row (:branches v))})))))

(defn handle-action-redo-to
  "MCP `action_redo_to` — params: {:commit-id :scope}. Re-apply a SPECIFIC
   reverted child of HEAD (the explicit divergence selector), advancing HEAD to
   it. A non-candidate is rejected LOUD with the live option set."
  [{:keys [commit-id scope]}]
  (if-not (string? commit-id)
    (error-result "action_redo_to: commit-id (string) required; pass :commit-id, one of the candidates action_redo_branches lists")
    (let [res (aundo/redo-to commit-id {:scope scope})]
      (if (r/err? res)
        (text-result {:action_redo_to "error"
                      :error    (:error res)
                      :head     (:head res)
                      :branches (mapv candidate->row (:branches res))
                      :detail   (pr-str (dissoc res :error :ok :head :branches))})
        (let [v (:ok res)]
          (text-result {:action_redo_to "ok"
                        :redone (:redone v)
                        :head   (:head v)}))))))

(defn handle-action-checkout
  "MCP `action_checkout` — params: {:commit-id :scope}. Reconstruct the
   workspace at `commit-id`: undo back to it (ancestor), replay forward to it
   (descendant), or — when it sits on a DIVERGENT branch — walk to the merge-base
   and replay forward (off-branch). Only genuinely disjoint histories stay
   :off-branch."
  [{:keys [commit-id scope]}]
  (if-not (string? commit-id)
    (error-result "action_checkout: commit-id (string) required; pass :commit-id, an ActionCommit id from action_log")
    (let [res (aundo/checkout commit-id {:scope scope})]
      (if (r/err? res)
        (text-result {:action_checkout "error"
                      :error  (:error res)
                      :reason (some-> (:reason res) name)
                      :detail (pr-str (dissoc res :error :ok :reason))})
        (let [v (:ok res)]
          (text-result (cond-> {:action_checkout "ok" :head (:head v)}
                         (:noop v)                  (assoc :noop true)
                         (:adt/variant v)           (assoc :variant (name (:adt/variant v)))
                         (contains? v :merge-base)  (assoc :merge-base (:merge-base v))
                         (contains? v :undone)      (assoc :undone (:undone v))
                         (contains? v :redone)      (assoc :redone (:redone v)))))))))
