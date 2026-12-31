;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.emit
  "Pure formula-kernel emission: name derivation, ?var substitution,
   per-construct renderers (emit-form), whole-file rendering (render-ns),
   and the lawful lowering of a BlueprintDelta into the CartoPatch monoid
   (delta->patch). No IO."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [rewrite-clj.zip :as z]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as kp]
            [hive-carto.artisan.carto.plan.ns-form :as nsf]
            [hive-spi.schema.registry :as reg]
            [hive-carto.cartography.formulas.schema :as fsch]
            [hive-carto.cartography.formulas.emit.names :as names]
            [hive-carto.cartography.formulas.emit.template :as template]
            [hive-carto.cartography.formulas.emit.hygiene :as hygiene]
            [hive-carto.cartography.formulas.emit.registry-plan :as registry-plan]
            [hive-carto.cartography.formulas.emit.safety :as safety]
            [hive-carto.cartography.formulas.emit.qa :as qa]
            [hive-shape.emit.render :as render]
            [hive-shape.emit.code :as shape]
            [hive-carto.cartography.formulas.emit.schema-registry :as sreg]
            [hive-carto.cartography.formulas.faults :as faults]
            [hive-carto.artisan.carto.kernel.target :as ktarget]))

(declare qa-method-suite-forms qa-manifest-forms test-ns-requires
         project-relative-file? adapter-safety-error binding-safety-error
         formula-registry-plan
         hygiene-lint requires-used-in map-required-entries
         subst-vars
         camel->kebab derive-names adapter-names method-kw method-in-forms)

;; =============================================================================
;; Names
;; =============================================================================

;; =============================================================================
;; ?var substitution
;; =============================================================================

;; =============================================================================
;; Required entries (local, src-safe: hive-schemas.test is test-alias-only)
;; =============================================================================

;; =============================================================================
;; Hygiene lint
;; =============================================================================

;; =============================================================================
;; Renderers (emit-form)
;; =============================================================================

(defmulti emit-form
  "Render one form-gen against ctx {:bindings :names :mode [:method] [:adapter]}
   -> {:source string :requires [req-spec]}. No :default: an unknown :gen
   fails loud at dispatch."
  (fn [form-gen _ctx] (:gen form-gen)))

(defmethod emit-form :cppb/hoisted-boundary-fn
  [_ {:keys [bindings names]}]
  (let [body (:boundary-body bindings)]
    {:forms   [(list 'defn (symbol (:fn-name names))
                     "Boundary: the hoisted effectful body."
                     (mapv symbol (:harvest-args bindings))
                     (render/raw body))]
     :requires (vec (requires-used-in (:harvest-requires bindings) body))}))

(defmethod emit-form :poly/defmethod-default
  [_ {:keys [bindings names]}]
  (let [multi-sym (symbol (str (:multi-name names)))
        err-key   (:err-key bindings)
        variadic? (boolean (:variadic? bindings))
        arg-syms  (mapv #(symbol (str "_arg" %)) (range (:arity bindings)))
        arglist   (if variadic? '[& _args] arg-syms)
        args-form (if variadic? (list 'vec '_args) arg-syms)]
    {:forms   [(list 'defmethod multi-sym :default arglist
                     (list 'r/err err-key {:args args-form}))]
     :requires [{:ns "hive-dsl.result" :as "r"}]}))

(defmethod emit-form :schema/register-all
  [_ {:keys [bindings names registry-plan]}]
  (let [port?    (contains? bindings :port-name)
        port-sym (when port? (symbol "port" (:port-sym names)))]
    {:forms
     (into (cond-> (sreg/core-forms registry-plan)
             port? (into (sreg/port-forms port-sym (:methods bindings)))
             true  (conj (sreg/registry-form port? (:port-kw names))))
           sreg/api-forms)
     :requires
     (cond-> sreg/base-requires
       port? (into sreg/port-requires))}))

(defmethod emit-form :poly/defprotocol
  [_ {:keys [bindings names]}]
  (let [method-sig
        (fn [method]
          (shape/code
           (~(:name method) [this ~@(:args method)]
            ~(or (:doc method)
                 (str "Contract: " (pr-str (:in-schema method))
                      " -> " (pr-str (:out-schema method)) ".")))))]
    {:forms
     [(shape/code
       (defprotocol ~(symbol (:port-sym names))
         ~(str "Port: " (or (:description bindings) (:port-sym names)) ".")
         ~@(map method-sig (:methods bindings))))]
     :requires []}))

(defmethod emit-form :poly/in-memory-adapter
  [_ {:keys [bindings names]}]
  (let [methods (:methods bindings)
        seed-form (into [:map]
                        (map (fn [method]
                               [(method-kw method) (:out-schema method)]))
                        methods)
        state-impl
        (fn [method]
          (shape/code
           (~(:name method) [_ ~@(:args method)]
            (get @state ~(method-kw method)))))]
    {:forms
     [(shape/code
       (defrecord InMemory [state]
         ~(symbol "port" (:port-sym names))
         ~@(map state-impl methods)))
      (shape/code
       (defn make-in-memory
         "Reference adapter over a seeded state atom keyed by method name."
         [seed]
         (->InMemory (atom seed))))
      (shape/code (def seed-schema (schema/schema ~seed-form)))
      (shape/code (def seed-generator (schema/generator seed-schema)))]
     :requires [{:ns "?base-ns.port" :as "port"}
                {:ns "?base-ns.schema" :as "schema"}]}))

(defmethod emit-form :poly/defrecord-stub
  [_ {:keys [bindings names adapter]}]
  (let [adapter-kw (keyword (:adapter-key names))
        stub-impl
        (fn [method]
          (shape/code
           (~(:name method) [_ ~@(:args method)]
            (throw (ex-info "not-implemented"
                            {:formula :dip-port
                             :adapter ~adapter-kw
                             :method ~(list 'quote (:name method))})))))]
    {:forms
     [(shape/code
       (defrecord ~(symbol (:adapter-sym names))
                  ~(mapv #(symbol (str %)) (or (:fields adapter) []))
         ~(symbol "port" (:port-sym names))
         ~@(map stub-impl (:methods bindings))))]
     :requires [{:ns "?base-ns.port" :as "port"}]}))

(defmethod emit-form :poly/factory-fn
  [_ {:keys [names adapter]}]
  (let [fields (mapv #(symbol (str %)) (or (:fields adapter) []))
        adapter-sym (:adapter-sym names)]
    {:forms
     [(shape/code
       (defn ~(symbol (str "make-" (:adapter-key names)))
         ~(str "Factory: " adapter-sym " adapter.")
         ~fields
         (~(symbol (str "->" adapter-sym)) ~@fields)))]
     :requires []}))

(defmethod emit-form :cppb/pipeline-fns
  [_ {:keys [bindings names]}]
  (let [port-arg (symbol (:port-name names))
        delegation
        (fn [method]
          (shape/code
           (defn ~(:name method)
             "Pipeline: pure delegation to the port."
             ~(into [port-arg] (:args method))
             (~(symbol "port" (str (:name method)))
              ~port-arg ~@(:args method)))))
        contract
        (fn [method]
          (shape/code
           (m/=> ~(:name method)
                 (schema/schema
                  [:=> ~(into [:cat (:port-kw names)] (method-in-forms method))
                   ~(:out-schema method)]))))]
    {:forms (into []
                  (mapcat (juxt delegation contract))
                  (:methods bindings))
     :requires [{:ns "?base-ns.port" :as "port"}
                {:ns "?base-ns.schema" :as "schema"}
                {:ns "malli.core" :as "m"}]}))

(defmethod emit-form :cppb/boundary-fn
  [_ {:keys [bindings names]}]
  (let [port-arg (symbol (:port-name names))
        boundary-fn
        (fn [method]
          (shape/code
           (defn ~(symbol (str (:name method) "!"))
             "Boundary: effectful entry point. Inject a concrete adapter."
             ~(into [port-arg] (:args method))
             (~(symbol "core" (str (:name method)))
              ~port-arg ~@(:args method)))))]
    {:forms (mapv boundary-fn (:methods bindings))
     :requires [{:ns "?base-ns.core" :as "core"}]}))

(defmethod emit-form :test/trifecta
  [_ {:keys [bindings names registry-plan]}]
  {:forms (into []
                (mapcat #(qa-method-suite-forms bindings names registry-plan %))
                (:methods bindings))
   :requires test-ns-requires})

(defmethod emit-form :test/lsp-doseq
  [_ {:keys [bindings names registry-plan]}]
  {:forms (qa-manifest-forms bindings names registry-plan)
   :requires []})

;; =============================================================================
;; Whole-file rendering
;; =============================================================================

(defn- merge-require-group
  "Merge req-specs that share a :ns into one spec: first :as wins, :refer unioned."
  [[ns-str group]]
  (let [alias  (some :as group)
        refers (vec (distinct (mapcat :refer group)))]
    (cond-> {:ns ns-str}
      alias        (assoc :as alias)
      (seq refers) (assoc :refer refers))))

(defn- merge-requires
  "Dedupe + merge req-specs by :ns (first :as wins, :refer unioned), sorted."
  [reqs]
  (->> reqs
       (group-by :ns)
       (map merge-require-group)
       (sort-by :ns)
       vec))

(defn- for-each-key->item-key
  "Singularize a :for-each collection key: :adapters -> :adapter."
  [coll-key]
  (keyword (str/replace (name coll-key) #"s$" "")))

(defn- for-each-items
  "The bound collection for a form-gen's :for-each key. Throws ::unbound-for-each
   when the key is absent from bindings (an empty bound collection is legitimate
   and renders zero forms)."
  [ctx coll-key]
  (if (contains? (:bindings ctx) coll-key)
    (get (:bindings ctx) coll-key)
    (throw (ex-info "unbound :for-each collection"
                    {::unbound-for-each coll-key}))))

(defn- item-ctx
  "ctx with one :for-each item bound under item-key; :adapter items additionally
   merge their per-adapter names."
  [ctx item-key item]
  (cond-> (assoc ctx item-key item)
    (= item-key :adapter) (assoc :names (adapter-names (:names ctx) item))))

(defn- expand-form-gen
  "Emit one form-gen: once against ctx, or once per :for-each item."
  [ctx form-gen]
  (if-let [coll-key (:for-each form-gen)]
    (let [item-key (for-each-key->item-key coll-key)]
      (mapv (fn [item] (emit-form form-gen (item-ctx ctx item-key item)))
            (for-each-items ctx coll-key)))
    [(emit-form form-gen ctx)]))

(defn- expand-form-gens
  "Run every form-gen of `ns-spec`, expanding form-level :for-each over the
   bound collection. See expand-form-gen; a :for-each key ABSENT from bindings
   throws ::unbound-for-each (render-ns converts it to r/err)."
  [ns-spec ctx]
  (mapcat (fn [form-gen] (expand-form-gen ctx form-gen)) (:forms ns-spec)))

(defn- emitted-source
  "Source of one emit-form result: legacy :source string, or :forms data
   rendered through emit.render."
  [emitted]
  (or (:source emitted)
      (render/render-forms (:forms emitted))))

(defn- prepared-ctx
  "GATE 1 of `render-stages` (:unsafe-binding). Validate caller bindings +
   adapter, then enrich the render-state's :ctx with derived :names and the
   formula :registry-plan.
   r/ok render-state | r/err FormulaFault :formula/unsafe-binding."
  [{:keys [ctx] :as st}]
  (if-let [err (or (binding-safety-error (:bindings ctx))
                   (when-let [adapter (:adapter ctx)]
                     (adapter-safety-error [adapter])))]
    (faults/refuse :formula/unsafe-binding err)
    (let [base-names (or (:names ctx) (derive-names (:bindings ctx)))
          names      (if-let [adapter (:adapter ctx)]
                       (adapter-names base-names adapter)
                       base-names)]
      (r/ok (assoc st :ctx
                   (assoc ctx
                          :names names
                          :registry-plan
                          (formula-registry-plan (:bindings ctx))))))))

(defn- safe-target
  "GATE 2 of `render-stages` (:unsafe-render-target). Substitute + validate the
   ns-spec's :ns and :file targets against the prepared :names.
   r/ok render-state | r/err FormulaFault :formula/unsafe-render-target, or the
   bare :formula/unbound-var Result raised by `subst-vars` (still an r/err, but
   outside the FormulaFault taxonomy)."
  [{:keys [ns-spec ctx] :as st}]
  (let [names (:names ctx)]
    (r/let-ok [ns-str (subst-vars (:ns ns-spec) names)
               file   (subst-vars (:file ns-spec) names)]
      (cond
        (not (fsch/legal-clojure-ns? ns-str))
        (faults/refuse :formula/unsafe-render-target
                       {:field :ns :reason :unsafe-namespace})

        (not (project-relative-file? file))
        (faults/refuse :formula/unsafe-render-target
                       {:field :file :reason :unsafe-path})

        :else
        (r/ok (assoc st :target {:ns ns-str :file file}))))))

(defn- emitted-forms
  "GATE 3 of `render-stages` (:emit-failure). Expand every form-gen, mapping the
   KNOWN emit-time throws to typed refusals.
   r/ok render-state | r/err FormulaFault :formula/invalid-method-schema |
   :formula/unbound-for-each. An ExceptionInfo matching neither shape is
   RE-THROWN, never swallowed into a Result."
  [{:keys [ns-spec ctx] :as st}]
  (try
    (r/ok (assoc st :emitted (vec (expand-form-gens ns-spec ctx))))
    (catch clojure.lang.ExceptionInfo e
      (let [data (ex-data e)]
        (cond
          (or (contains? data ::invalid-schema)
              (contains? data ::registry-plan/invalid-schema))
          (faults/refuse :formula/invalid-method-schema
                         {:schema (or (::invalid-schema data)
                                      (::registry-plan/invalid-schema data))})

          (contains? data ::unbound-for-each)
          (faults/refuse :formula/unbound-for-each
                         {:for-each (::unbound-for-each data)})

          :else (throw e))))))

(defn- resolve-require-ns
  "Substitute + validate one emitted require's :ns against `names`.
   r/ok req' | r/err FormulaFault :formula/unsafe-render-target."
  [names req]
  (r/let-ok [ns-str (subst-vars (:ns req) names)]
    (if (fsch/legal-clojure-ns? ns-str)
      (r/ok (assoc req :ns ns-str))
      (faults/refuse :formula/unsafe-render-target
                     {:field :require :reason :unsafe-namespace}))))

(defn- resolved-requires
  "GATE 4 of `render-stages` (:unsafe-require-target). Substitute + validate every
   emitted require's :ns, then dedupe/merge into the final sorted require list.
   r/ok render-state | r/err FormulaFault :formula/unsafe-render-target, or the
   bare :formula/unbound-var `subst-vars` raises through `resolve-require-ns`."
  [{:keys [ctx emitted] :as st}]
  (let [names (:names ctx)
        reqs  (reduce (fn [acc req]
                        (let [res (resolve-require-ns names req)]
                          (if (r/err? res) (reduced res) (conj acc (:ok res)))))
                      []
                      (mapcat :requires emitted))]
    (if (r/err? reqs)
      reqs
      (r/ok (assoc st :requires (merge-requires reqs))))))

(defn- parse-error
  "nil if `source` reads clean; otherwise the reader's error message."
  [source]
  (try
    (z/of-string source)
    nil
    (catch Exception e (ex-message e))))

(defn- checked-source
  "GATE 5 of `render-stages` (:source-integrity). Assemble the ns source from its
   ns-form + emitted forms, then gate it: the source must parse AND be
   hygiene-clean. Produces both `:source` (whole-file, ns-form first) and
   `:body` (the emitted forms alone, for insertion into an existing file).
   r/ok render-state | r/err FormulaFault :formula/unparsable | :formula/hygiene."
  [{:keys [target requires emitted] :as st}]
  (let [ns-str (:ns target)
        body   (str/join "\n\n" (map emitted-source emitted))
        source (str (nsf/build-ns-form ns-str requires) "\n\n" body "\n")]
    (if-let [msg (parse-error source)]
      (faults/refuse :formula/unparsable {:ns ns-str :message msg})
      (let [violations (hygiene-lint source)]
        (if (seq violations)
          (faults/refuse :formula/hygiene
                         {:violations (vec violations) :ns ns-str})
          (r/ok (assoc st :source source :body body)))))))

(def render-stages
  "PRECEDENCE AS DATA — the ordered gate chain `render-ns` folds with `r/bind`.
   The FIRST gate to refuse wins, so the order is inspectable and testable
   instead of implied by let-ok nesting.

   :id       stable gate identity
   :stage    var of (fn [render-state] -> r/ok render-state | r/err FormulaFault)
   :faults   CLOSED set of FormulaFault variants this gate may raise
   :produces the render-state key this gate contributes"
  [{:id       :unsafe-binding
    :stage    #'prepared-ctx
    :faults   #{:formula/unsafe-binding}
    :produces :ctx}
   {:id       :unsafe-render-target
    :stage    #'safe-target
    :faults   #{:formula/unsafe-render-target}
    :produces :target}
   {:id       :emit-failure
    :stage    #'emitted-forms
    :faults   #{:formula/invalid-method-schema :formula/unbound-for-each}
    :produces :emitted}
   {:id       :unsafe-require-target
    :stage    #'resolved-requires
    :faults   #{:formula/unsafe-render-target}
    :produces :requires}
   {:id       :source-integrity
    :stage    #'checked-source
    :faults   #{:formula/unparsable :formula/hygiene}
    :produces :source}])

(def ^:private render-products
  "render-state keys the public render-ns value is projected from. Each one is
   produced by a gate in `render-stages`; :body is the forms-only co-product of
   the :source-integrity gate."
  [:target :emitted :requires :source :body])

(defn- rendered-value
  "Project a fully folded render-state into render-ns's ok value. Throws
   ::incomplete-render when a product is missing: a short or mis-edited
   `render-stages` is a programming defect that must FAIL LOUD — it must never
   surface as an ok Result carrying a nil :source."
  [st]
  (let [missing (into [] (remove #(some? (get st %))) render-products)]
    (when (seq missing)
      (throw (ex-info "render-ns stage chain produced an incomplete render"
                      {::incomplete-render missing})))
    {:ns       (:ns (:target st))
     :file     (:file (:target st))
     :source   (:source st)
     :body     (:body st)
     :requires (:requires st)}))

(defn- run-stages
  "Fold `stages` over the seed render-state with `r/bind`. The first gate to
   refuse short-circuits and its r/err travels back UNCHANGED."
  [stages st]
  (reduce (fn [acc {:keys [stage]}] (r/bind acc stage))
          (r/ok st)
          stages))

(defn render-ns
  "Render `ns-spec` under ctx {:bindings :mode [:names] [:adapter]} into
   r/ok {:ns :file :source :requires} | r/err.

   A fold over `render-stages` — see that vector for the gate order. Every
   refusal is a FormulaFault inside r/err (`:error` = `:adt/variant`), except
   the bare :formula/unbound-var `subst-vars` raises, which reaches here
   through GATE 2 (`safe-target`) and GATE 4 (`resolve-require-ns`).
   Post-conditions: bindings are safe, targets are safe, source parses,
   hygiene-lint is empty."
  [ns-spec ctx]
  (r/map-ok (run-stages render-stages {:ns-spec ns-spec :ctx ctx})
            rendered-value))

(m/=> render-ns [:=> [:cat :map :map] fsch/result-of])

;; =============================================================================
;; Delta -> CartoPatch (monoid homomorphism)
;; =============================================================================

(defmulti op->patch
  "Lower one BlueprintDelta op into an atomic CartoPatch. No :default: an
   unsupported :op fails loud at dispatch (delta->patch converts it to r/err)."
  :op)

(defmethod op->patch :create-ns
  [{:keys [file source]}]
  (kp/carto-patch :patch/create-file {:file file :ns-form source}))

(defmethod op->patch :insert-form
  [{:keys [file source]}]
  (kp/carto-patch :patch/insert-form {:file file :body source :after nil}))

(defmethod op->patch :add-require
  [{:keys [file ns as]}]
  (kp/carto-patch :patch/add-require {:file file :ns ns :as as}))

(defmethod op->patch :noop
  [_]
  kp/empty-patch)

(def ^:private delta-schema
  (delay (reg/schema :hive.formula/delta)))

(defn delta->patch
  "Lower a BlueprintDelta into the CartoPatch monoid. r/ok CartoPatch |
   r/err :formula/invalid-delta | r/err :formula/unsupported-op (the first
   op with no op->patch method, pre-checked before any lowering)."
  [delta]
  (if-not (m/validate @delta-schema delta)
    (r/err :formula/invalid-delta {:explain (m/explain @delta-schema delta)})
    (let [ops (:ops delta)]
      (if-let [bad (first (remove #(contains? (methods op->patch) (:op %)) ops))]
        (r/err :formula/unsupported-op {:op bad})
        (if (empty? ops)
          (r/ok kp/empty-patch)
          (r/ok (apply kp/concat-patch (mapv op->patch ops))))))))

(defn- adt-variant-decl
  "One `defadt` variant declaration: the bare keyword of a field-less variant,
   else `[kw {field pred}]` with each field type spelled as its clojure.core
   predicate symbol (`:string` -> `string?`)."
  [{:keys [key fields]}]
  (if (seq fields)
    [key (into (sorted-map)
               (map (fn [[field t]] [field (symbol (str (name t) "?"))]))
               fields)]
    key))

(defmethod emit-form :adt/defadt
  [_ {:keys [bindings names]}]
  (let [adt-sym (symbol (str (:adt-name names)))
        dk      (:discriminator bindings)]
    {:forms
     [(apply list 'defadt adt-sym
             (str "Closed sum over the " (pr-str dk)
                  " discriminator: one variant per value the source "
                  "ladder answered, dispatched exhaustively with adt-case.")
             (map adt-variant-decl (:variants bindings)))]
     :requires [{:ns "hive-dsl.adt" :refer ["defadt"]}]}))

(defmethod emit-form :test/adt-contract
  [_ {:keys [bindings names]}]
  (let [adt-sym (symbol "adt" (str (:adt-name names)))
        ctor    (symbol "adt" (camel->kebab (str (:adt-name names))))
        vks     (mapv :key (:variants bindings))]
    {:forms
     [(list 'deftest (symbol (str (camel->kebab (str (:adt-name names))) "-contract"))
            (list 'testing "the sum declares exactly the variants the ladder answered"
                  (list 'is (list '= (set vks) (list :variants adt-sym))))
            (list 'testing "every variant constructs and reports itself"
                  (list 'doseq ['k vks]
                        (list 'is (list '= 'k (list :adt/variant (list ctor 'k)))))))]
     :requires [{:ns "clojure.test" :refer ["deftest" "is" "testing"]}
                {:ns "?base-ns.adt" :as "adt"}]}))

(m/=> delta->patch [:=> [:cat :map] fsch/result-of])

(defn greenfield-additive?
  "True iff every atomic op of `patch` is additive: :patch/create-file,
   :patch/add-require, or a :patch/insert-form into a file created by a
   PRECEDING :patch/create-file of the same patch (flatten order = apply
   order). An insert into a pre-existing file can redefine a var, so it is
   NOT additive."
  [patch]
  (loop [ops (kp/flatten-patch patch)
         created #{}]
    (if-let [op (first ops)]
      (case (:adt/variant op)
        :patch/create-file (recur (rest ops) (conj created (:file op)))
        :patch/add-require (recur (rest ops) created)
        :patch/insert-form (if (contains? created (:file op))
                             (recur (rest ops) created)
                             false)
        false)
      true)))

(m/=> greenfield-additive? [:=> [:cat :map] :boolean])

(defmethod emit-form :poly/defmulti-open
  [_ {:keys [bindings names]}]
  (let [multi-sym (symbol (str (:multi-name names)))
        dk (:dispatch-key bindings)
        err-kw (keyword (:base-ns names) "unhandled")
        fallback (:default-body bindings)
        arg (or (some-> (:harvest-arg bindings) str symbol) 'subject)
        doc (str "Open dispatch port on " (pr-str dk) ". Contract: "
                 (pr-str (:in-schema bindings)) " -> "
                 (pr-str (:out-schema bindings)) ".\n"
                 (if fallback
                   "Unhandled dispatch -> the source ladder's own default branch, carried verbatim."
                   (str "Unhandled dispatch -> r/err " (pr-str err-kw) "."))
                 " Extend via defmethod.")]
    {:forms
     [(list 'defmulti multi-sym doc dk :default (render/auto-kw "unhandled"))
      (list 'defmethod multi-sym (render/auto-kw "unhandled") [arg]
            (if fallback
              (render/raw fallback)
              (list 'r/err err-kw
                    {:dispatch (list dk 'subject) :subject 'subject})))]
     :requires (if fallback
                 (vec (requires-used-in (:harvest-requires bindings) fallback))
                 [{:ns "hive-dsl.result" :as "r"}])}))

(defmethod emit-form :poly/defmethod-stub
  [_ {:keys [bindings names variant]}]
  (let [multi-sym (symbol "multi" (str (:multi-name names)))
        vk (:key variant)
        body (get-in bindings [:variant-bodies vk])]
    (if body
      {:forms [(list 'defmethod multi-sym vk
                     [(symbol (str (:harvest-arg bindings)))]
                     (render/raw body))]
       :requires (into [{:ns "?base-ns.multi" :as "multi"}]
                       (requires-used-in (:harvest-requires bindings) body))}
      {:forms [(list 'defmethod multi-sym vk '[subject]
                     (list 'throw
                           (list 'ex-info "not-implemented"
                                 {:formula :multi-dispatch
                                  :variant vk
                                  :subject 'subject})))]
       :requires [{:ns "?base-ns.multi" :as "multi"}]})))

(defmethod emit-form :test/multi-contract
  [_ {:keys [bindings names registry-plan mode]}]
  (let [multi-sym (symbol "multi" (str (:multi-name names)))
        dk (:dispatch-key bindings)
        vks (mapv :key (:variants bindings))
        fallback? (some? (:default-body bindings))
        ;; A variant is HARVESTED when the brownfield ladder carried a body
        ;; for it; every other declared variant is a throwing stub. Brownfield
        ;; has no stub escape: a stub there is a missed branch and must fail.
        ;; Greenfield stubs are not executed, they are listed as needs-review.
        harvested? #(some? (get-in bindings [:variant-bodies %]))
        brownfield? (= :brownfield mode)
        lsp-vks (if brownfield? vks (filterv harvested? vks))
        stub-vks (if brownfield? [] (vec (remove harvested? vks)))
        base-value (hive-carto.cartography.formulas.emit.registry-plan/gen-value
                    registry-plan (:in-schema bindings))
        registered
        (map (fn [vk]
               (list 'is (list 'contains? (list 'methods multi-sym) vk)))
             vks)
        unknown (list multi-sym
                      (list 'assoc 'base dk (render/auto-kw "unknown")))
        lsp-block
        (list 'testing
              "LSP: every executed variant satisfies the out contract (a throwing variant fails)"
              (list 'doseq ['k lsp-vks]
                    (list 'is
                          (list 'schema/validate
                                (:out-schema bindings)
                                (list multi-sym (list 'assoc 'base dk 'k)))
                          (list 'str 'k))))
        review-def
        (list 'def 'multi-contract-needs-review
              "Declared variants still carrying the formula's throwing stub: not executed by the LSP check, they need a body before they can be proved."
              {(render/auto-kw "lsp")
               {:reason :throwing-variant-stubs
                :status :needs-review
                :variants stub-vks}})
        totality
        (if fallback?
          (list 'testing
                "dispatch totality: an unknown kind still falls through to the ladder's own default branch"
                (list 'is (list 'not (list 'r/err? unknown))))
          (list 'testing
                "dispatch totality: unknown kind hits the default err method"
                (list 'is (list 'r/err? unknown))))
        registered-block (concat (list 'testing "declared variants are registered")
                                 registered)
        contract-test
        (list 'deftest (symbol (str (:multi-name names) "-contract"))
              (apply list 'let ['base base-value]
                     totality
                     registered-block
                     (when (seq lsp-vks) [lsp-block])))]
    {:forms
     (cond-> []
       (seq stub-vks) (conj review-def)
       true (conj contract-test))
     :requires [{:ns "clojure.test" :refer ["deftest" "is" "testing"]}
                {:ns "?base-ns.multi" :as "multi"}
                {:ns "?base-ns.methods"}
                {:ns "?base-ns.schema" :as "schema"}
                {:ns "hive-dsl.result" :as "r"}]}))

(defmethod op->patch :move-forms
  [{:keys [target-file moves]}]
  (apply kp/concat-patch
         (mapcat (fn [{:keys [qn file source]}]
                   [(kp/carto-patch :patch/delete-form {:qn qn :file file})
                    (kp/carto-patch :patch/insert-form
                                    {:file target-file :body source :after nil})])
                 moves)))

(defmethod op->patch :rewrite-form
  [{:keys [qn file source at]}]
  (kp/carto-patch :patch/replace-form
                  (cond-> {:qn qn :file file :new-body source}
                    at (assoc :target (ktarget/file-position-target
                                       {:file file :line (:line at)
                                        :col (:col at) :qn qn})))))

(defmethod op->patch :delete-form
  [{:keys [qn file at]}]
  (kp/carto-patch :patch/delete-form
                  (cond-> {:qn qn :file file}
                    at (assoc :target (ktarget/file-position-target
                                       {:file file :line (:line at)
                                        :col (:col at) :qn qn})))))

(def camel->kebab #'hive-carto.cartography.formulas.emit.names/camel->kebab)

(def derive-names #'hive-carto.cartography.formulas.emit.names/derive-names)

(def ^:private adapter-names #'hive-carto.cartography.formulas.emit.names/adapter-names)

(def ^:private method-kw #'hive-carto.cartography.formulas.emit.names/method-kw)

(def ^:private method-in-forms #'hive-carto.cartography.formulas.emit.names/method-in-forms)

(def subst-vars #'hive-carto.cartography.formulas.emit.template/subst-vars)

(def hygiene-lint #'hive-carto.cartography.formulas.emit.hygiene/hygiene-lint)

(def requires-used-in #'hive-carto.cartography.formulas.emit.hygiene/requires-used-in)

(def map-required-entries #'hive-carto.cartography.formulas.emit.hygiene/map-required-entries)

(def ^:private formula-registry-plan #'hive-carto.cartography.formulas.emit.registry-plan/formula-registry-plan)

(def ^:private project-relative-file? #'hive-carto.cartography.formulas.emit.safety/project-relative-file?)

(def ^:private adapter-safety-error #'hive-carto.cartography.formulas.emit.safety/adapter-safety-error)

(def ^:private binding-safety-error #'hive-carto.cartography.formulas.emit.safety/binding-safety-error)

(def ^:private qa-method-suite-forms #'hive-carto.cartography.formulas.emit.qa/qa-method-suite-forms)

(def ^:private qa-manifest-forms #'hive-carto.cartography.formulas.emit.qa/qa-manifest-forms)

(def ^:private test-ns-requires hive-carto.cartography.formulas.emit.qa/test-ns-requires)