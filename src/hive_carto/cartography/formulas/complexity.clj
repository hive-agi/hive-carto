;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.complexity
  "Register preview-only action plans for complexity smells."
  (:require [hive-carto.cartography.detectors.complexity :as complexity]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as reg]
            [hive-carto.cartography.formulas.edges :as edges]
            [hive-carto.artisan.action-algebra.request :as request]
            [hive-carto.cartography.detectors.cut-point :as cut-point]
            [hive-carto.cartography.detectors.cut-plan :as cut-plan]
            [hive-carto.cartography.detectors.rebinding :as rebinding]))

(defn hydrate-smell
  "Fill missing metrics and default-threshold dimensions for supported smells
   from their fetched source. Preserve supplied fields and leave other or
   unreadable smells unchanged."
  [{:keys [kind source metrics dimensions] :as smell}]
  (if (and (#{:nesting-depth :rebinding :body-loc} kind) (string? source)
           (or (nil? metrics) (nil? dimensions)))
    (if-let [measured (:ok (complexity/metrics-of source))]
      (cond-> smell
        (nil? metrics) (assoc :metrics measured)
        (nil? dimensions) (assoc :dimensions
                                 (complexity/over-thresholds measured complexity/default-thresholds)))
      smell)
    smell))

(defn- bind-request
  "Bind-out Result for an action-plan Result `planned`. An error becomes
   `:formula/insufficient-smell` carrying the smell's qn and the error as
   `:cause`."
  [{:keys [qn]} planned]
  (if (r/ok? planned)
    (r/ok {:mode :brownfield :bindings {:action-plan (:ok planned)} :facts {:nses #{} :forms {}}})
    (r/err :formula/insufficient-smell {:qn qn :cause planned})))

(defn- bind-rebinding [{:keys [qn source metrics] :as smell}]
  (bind-request smell (if (string? source)
                        (rebinding/rebinding-action-plan qn nil source (or (:rebinding metrics) 0))
                        (r/err :formula/missing-source {}))))

(def ^:private extract-stage-params
  "Request contract of the extract-stage formula: one action_plan request with
   a nonempty first cut point, optionally its range end, every cut of a
   multi-cut plan, and the plan's measure."
  [:map {:closed true}
   [:command [:= "action_plan"]]
   [:verb [:= "extract-stage"]]
   [:qn :string]
   [:cut-point [:vector {:min 1} nat-int?]]
   [:cut-end {:optional true} nat-int?]
   [:cuts {:optional true} [:vector {:min 2} [:map {:closed true}
                                               [:cut-point [:vector {:min 1} nat-int?]]
                                               [:cut-end {:optional true} nat-int?]]]]
   [:cut-plan {:optional true} :map]])

(defn- plan-fields
  "Request fields of the measured cut plan `p`: its first cut as :cut-point
   (and :cut-end), every cut as :cuts when there are several, and its
   :low-value? flag and before/after measure under :cut-plan."
  [p]
  (let [[cut & more] (:cuts p)]
    (cond-> (select-keys cut [:cut-point :cut-end])
      more (assoc :cuts (:cuts p))
      true (assoc :cut-plan (select-keys p [:shape :before :after :lifted-lines :low-value?])))))

(defn- bind-extract-stage
  "Bind an extract-stage request from the measured cut plan of the smell's
   source. A source the planner cannot cut falls back to `picker` (source ->
   Result of a cut point), flagged :low-value?."
  [picker {:keys [qn source] :as smell}]
  (bind-request smell (if (string? source)
                        (let [planned (cut-plan/plan source)]
                          (if (r/ok? planned)
                            (r/ok (request/action-plan-request
                                   "extract-stage" qn (plan-fields (:ok planned))))
                            (r/let-ok [path (picker source)]
                              (r/ok (request/action-plan-request
                                     "extract-stage" qn {:cut-point path
                                                         :cut-plan {:low-value? true}})))))
                        (r/err :formula/missing-source {}))))

(defn- bind-nesting [smell]
  (bind-extract-stage cut-point/nesting-cut-point smell))

(defn- bind-body-loc [smell]
  (bind-extract-stage cut-point/body-loc-cut-point smell))

(def ^:private hydrated-smell
  (into complexity/ComplexitySmell
        [[:source {:optional true} :string]
         [:args {:optional true} [:vector :symbol]]
         [:requires {:optional true} [:vector :hive.formula/req-spec]]]))

(defn- register-formula!
  "Register the preview-only action-plan formula `formula-id` and its params
   contract `params-schema`. Result of the registered entry."
  [formula-id description params-schema]
  (let [params-key (keyword "hive.formula" (str (name formula-id) "-params"))]
    (reg/register-all! {params-key [:map {:closed true} [:action-plan params-schema]]})
    (r/let-ok [entry (registry/parse-entry
                      (pr-str {:formula/id formula-id
                               :formula/version 1
                               :name (name formula-id)
                               :description description
                               :mechanism :defn
                               :lens #{}
                               :modes #{:brownfield}
                               :params-schema params-key
                               :blueprint {:nses []}
                               :edges-fn :hive.formula.edges/action-plan
                               :obligations #{}
                               :certify {:required-tier :structural :post-tier :none
                                         :on-shortfall :needs-review}
                               :action-plan? true}))]
      (r/ok (registry/register! entry)))))

(defn- register-remediation!
  "Register the smell variant, `:when` predicate, bind-fn and rule that route a
   smell of `kind` to `formula-id`. The bind-fn is keyed by `kind`, so kinds
   sharing a formula keep their own bind-fn. Result of the registered rule."
  [kind formula-id bind-fn]
  (let [smell-key (keyword "hive.formula" (str "smell." (name kind)))
        pred-key  (keyword "smell" (str (name kind) "-kind"))
        bind-key  (keyword (name kind) "bind-request")
        rule      {:rule/id (keyword (str (name kind) "->" (name formula-id)))
                   :when [pred-key] :formula formula-id :bind-fn bind-key :confidence 0.7}]
    (reg/register-all! {smell-key [:and hydrated-smell [:map [:kind [:= kind]]]]})
    (rules/register-variant! kind smell-key)
    (rules/register-pred! pred-key #(= kind (:kind %)))
    (rules/register-bind! bind-key bind-fn)
    (r/let-ok [checked (rules/validate-rule rule {})]
      (r/ok (rules/register-rule! checked)))))

(def registered
  "Load-time hydrators, formulas, rules, smell variants and request contracts
   for complexity remediations: each formula registered once, each smell kind
   bound through its own bind-fn var."
  (do
    (edges/register! :hive.formula.edges/action-plan (constantly []))
    (rules/register-hydrator! :rebinding hydrate-smell)
    (rules/register-hydrator! :nesting-depth hydrate-smell)
    (rules/register-hydrator! :body-loc hydrate-smell)
    [(register-formula!
      :thread-the-chain "Propose threading one repeated let binding."
      [:map {:closed true}
       [:command [:= "action_plan"]]
       [:verb [:= "split-rebound-symbol"]]
       [:qn :string]
       [:symbol :string]
       [:proposed :string]
       [:allowed-new-edges [:vector {:min 1 :max 1}
                            [:map {:closed true} [:from :string] [:to [:= "clojure.core/->"]]]]]])
     (register-formula!
      :extract-stage "Propose one extractable subform as a stage cut point."
      extract-stage-params)
     (register-remediation! :rebinding :thread-the-chain #'bind-rebinding)
     (register-remediation! :nesting-depth :extract-stage #'bind-nesting)
     (register-remediation! :body-loc :extract-stage #'bind-body-loc)]))
