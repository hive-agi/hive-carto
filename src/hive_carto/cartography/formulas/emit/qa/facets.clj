(ns hive-carto.cartography.formulas.emit.qa.facets
  "QA constructs as an open registry. Each facet supplies its emitted form, the
   names of the test vars that form defines, the manifest entries citing them,
   and its requires."
  (:require [hive-carto.cartography.formulas.emit.names :as names]
            [hive-carto.cartography.formulas.emit.qa.schema :as qa-schema]
            [hive-carto.cartography.formulas.emit.registry-plan :as rplan]
            [hive-shape.emit.code :as shape]
            [malli.core :as m]))

(declare facet-order generative-cases trifecta-rows qa-facet facet-requires)

(def facet-order
  "Emission order of the QA constructs within one method's suite."
  [:qa/trifecta :qa/property :qa/mutation :qa/golden :qa/integration])

(def generative-cases
  "Iterations for every generative facet, and the manifest's planned-cases."
  200)

(def ^:private trifecta-vars
  "Vars deftrifecta-from-schema defines, as [opt suffix facet engine planned].
   A nil opt is unconditional; otherwise the var appears when that opt is truthy.
   A planned of :num-tests is read from the opts map."
  [[nil          "-conformance"     :test/conformance     :test.check            :num-tests]
   [:rel         "-relation"        :test/relation        :test.check            :num-tests]
   [:idempotent? "-idempotent"      :test/idempotent      :test.check            :num-tests]
   [:contract    "-contract"        :test/contract        :malli.generator/check nil]
   [:mutation    "-mutants-present" :test/mutants-present :hive-test.mutation    1]
   [:mutation    "-mutations"       :test/mutation        :hive-test.mutation    1]
   [:golden-path "-golden"          :test/golden          :hive-test.golden      1]])

(defn- trifecta-rows
  "The [suffix facet engine planned] rows deftrifecta-from-schema defines for
   `opts`."
  [opts]
  (into []
        (keep (fn [[opt suffix facet engine planned]]
                (when (or (nil? opt) (get opts opt))
                  [suffix facet engine
                   (if (= :num-tests planned) (:num-tests opts) planned)])))
        trifecta-vars))

(defn- entry
  "One manifest row for `test-var` under `ctx`."
  [ctx facet test-var engine planned subjects covers]
  (cond-> (array-map :facet facet
                     :test-var (str (:test-ns ctx) "/" test-var)
                     :engine engine
                     :subjects (into (sorted-set) subjects)
                     :covers (into (sorted-set) covers))
    planned (assoc :planned-cases planned)))

(defmulti qa-facet
  "QA construct key + method ctx ->
   {:test-vars [str] :forms [form] :manifest [entry]}.
   No :default: an unknown facet fails loud at dispatch."
  (fn [facet-key _ctx] facet-key))

(m/=> qa-facet
      [:=> [:cat qa-schema/QaFacetKey qa-schema/QaCtx]
       qa-schema/QaFacetResult])

(defmulti facet-requires
  "QA construct key -> require specs its emitted forms need. No :default."
  identity)

;; ---------------------------------------------------------------------------
;; trifecta — one hst/deftrifecta-from-schema form defining several test vars
;; ---------------------------------------------------------------------------

(defmethod qa-facet :qa/trifecta
  [_ {:keys [base-ns names mname mname-str args no-args? in-forms out-schema
             qa-args core-qn port-qn schema-schema-qn
             port-schema-qn core-anchor port-anchor schema-anchor memory-anchor]
      :as ctx}]
  (let [port-sym (symbol "port" mname-str)
        port-arg (symbol (:port-name names))
        test-var (str mname "-tests")
        subjects [core-qn port-qn schema-schema-qn port-schema-qn]
        covers   [core-anchor port-anchor schema-anchor memory-anchor]
        opts
        (array-map
         :in (if no-args?
               (shape/code (schema/schema ~(:port-kw names)))
               (shape/code
                (schema/schema ~(into [:tuple (:port-kw names)] in-forms))))
         :out (shape/code (schema/schema ~out-schema))
         :rel (if no-args?
                (shape/code (fn [qa-port qa-out] (= qa-out (~port-sym qa-port))))
                (shape/code (fn [~(into ['qa-port] qa-args) qa-out]
                              (= qa-out (~port-sym qa-port ~@qa-args)))))
         :contract true
         :num-tests generative-cases
         :mutation false)
        rows (trifecta-rows opts)
        adapter-defn
        (when-not no-args?
          (shape/code
           (defn ~(symbol (str mname "*-of"))
             ~(str "Uncurried trifecta subject over ["
                   port-arg (names/args-str args) "].")
             [~(into [port-arg] args)]
             (~(symbol (str base-ns ".core") mname-str) ~port-arg ~@args))))
        trifecta
        (shape/code
         (hst/deftrifecta-from-schema ~(symbol test-var)
           ~(if no-args?
              (symbol (str base-ns ".core") mname-str)
              (symbol (str base-ns ".core-test") (str mname "*-of")))
           ~opts))]
    {:test-vars (mapv (fn [[suffix]] (str test-var suffix)) rows)
     :forms (cond-> []
              adapter-defn (conj adapter-defn)
              true (conj trifecta))
     :manifest (mapv (fn [[suffix facet engine planned]]
                       (entry ctx facet (str test-var suffix)
                              engine planned subjects covers))
                     rows)}))

(defmethod facet-requires :qa/trifecta
  [_]
  [{:ns "hive-schemas.test" :as "hst"}
   {:ns "?base-ns.core" :as "core"}
   {:ns "?base-ns.port" :as "port"}
   {:ns "?base-ns.schema" :as "schema"}])

;; ---------------------------------------------------------------------------
;; property — port delegation under generated inputs
;; ---------------------------------------------------------------------------

(defmethod qa-facet :qa/property
  [_ {:keys [mname out-schema generator-bindings spy-form core-call expected-calls
             core-qn port-qn schema-generator-qn schema-validate-qn
             core-anchor port-anchor schema-anchor]
      :as ctx}]
  (let [test-var (str mname "-delegation-property")]
    {:test-vars [test-var]
     :forms
     [(shape/code
       (defspec ~(symbol test-var) ~generative-cases
         (prop/for-all ~generator-bindings
           (let [qa-calls (atom [])
                 qa-port ~spy-form
                 qa-actual ~core-call]
             (and (= qa-expected qa-actual)
                  (= ~expected-calls @qa-calls)
                  (schema/validate ~out-schema qa-actual))))))]
     :manifest
     [(entry ctx :test/property test-var :test.check generative-cases
             [core-qn port-qn schema-generator-qn schema-validate-qn]
             [core-anchor port-anchor schema-anchor])]}))

(defmethod facet-requires :qa/property
  [_]
  [{:ns "clojure.test.check.clojure-test" :refer ["defspec"]}
   {:ns "clojure.test.check.properties" :as "prop"}
   {:ns "?base-ns.core" :as "core"}
   {:ns "?base-ns.port" :as "port"}
   {:ns "?base-ns.schema" :as "schema"}])

;; ---------------------------------------------------------------------------
;; mutation — deftest-mutations over a port-bypassing mutant
;; ---------------------------------------------------------------------------

(defmethod qa-facet :qa/mutation
  [_ {:keys [base-ns mname mname-str out-schema qa-args fixed-args fixed-out
             spy-form core-call expected-calls core-qn port-qn schema-validate-qn
             core-anchor port-anchor schema-anchor]
      :as ctx}]
  (let [test-var (str mname "-mutation")
        fixed-bindings (into ['qa-expected fixed-out]
                             (mapcat vector qa-args fixed-args))]
    {:test-vars [test-var]
     :forms
     [(shape/code
       (hmut/deftest-mutations ~(symbol test-var)
         ~(symbol (str base-ns ".core") mname-str)
         [["bypass-port" (fn [& _] (Object.))]]
         (fn []
           (let ~(into fixed-bindings
                       ['qa-calls (shape/code (atom []))
                        'qa-port spy-form
                        'qa-actual core-call])
             (is (= qa-expected qa-actual))
             (is (= ~expected-calls @qa-calls))
             (is (schema/validate ~out-schema qa-actual))))))]
     :manifest
     [(entry ctx :test/mutation test-var :hive-test.mutation 1
             [core-qn port-qn schema-validate-qn]
             [core-anchor port-anchor schema-anchor])]}))

(defmethod facet-requires :qa/mutation
  [_]
  [{:ns "clojure.test" :refer ["is"]}
   {:ns "hive-test.mutation" :as "hmut"}
   {:ns "?base-ns.core" :as "core"}
   {:ns "?base-ns.port" :as "port"}
   {:ns "?base-ns.schema" :as "schema"}])

;; ---------------------------------------------------------------------------
;; golden — snapshot against the generated in-memory reference adapter
;; ---------------------------------------------------------------------------

(defmethod qa-facet :qa/golden
  [_ {:keys [bindings registry-plan base-ns mname mname-str
             fixed-args fixed-out core-qn port-qn memory-factory-qn
             core-anchor port-anchor schema-anchor memory-anchor]
      :as ctx}]
  (let [core-sym (symbol "core" mname-str)
        test-var (str mname "-golden")
        seed (into {}
                   (map (fn [candidate]
                          [(names/method-kw candidate)
                           (rplan/gen-value registry-plan
                                            (:out-schema candidate))]))
                   (:methods bindings))]
    {:test-vars [test-var]
     :forms
     [(shape/code
       (deftest ~(symbol test-var)
         (let [qa-path ~(str "formula/dip-port/" base-ns "/" mname-str ".edn")
               qa-expected-snapshot {:arguments ~fixed-args :output ~fixed-out}
               qa-port (ad/make-in-memory ~seed)
               qa-actual-snapshot
               {:arguments ~fixed-args
                :output ~(shape/code (~core-sym qa-port ~@fixed-args))}]
           (binding [hgolden/*store*
                     (gstore/memory-store {qa-path qa-expected-snapshot})]
             (hgolden/assert-golden qa-path qa-actual-snapshot)))))]
     :manifest
     [(assoc (entry ctx :test/golden test-var :hive-test.golden 1
                    [core-qn port-qn memory-factory-qn]
                    [core-anchor port-anchor schema-anchor memory-anchor])
             :oracle :generated-in-memory-reference)]}))

(defmethod facet-requires :qa/golden
  [_]
  [{:ns "clojure.test" :refer ["deftest"]}
   {:ns "hive-test.golden" :as "hgolden"}
   {:ns "hive-test.golden.store" :as "gstore"}
   {:ns "?base-ns.adapters.in-memory" :as "ad"}
   {:ns "?base-ns.core" :as "core"}])

;; ---------------------------------------------------------------------------
;; integration — the boundary entry point delegates identically
;; ---------------------------------------------------------------------------

(defmethod qa-facet :qa/integration
  [_ {:keys [mname qa-args out-schema generator-bindings spy-form expected-calls
             boundary-qn core-qn port-qn schema-generator-qn schema-validate-qn
             boundary-anchor core-anchor port-anchor schema-anchor]
      :as ctx}]
  (let [test-var (str mname "-boundary-integration")
        boundary-call (shape/code
                       (~(symbol "boundary" (str mname "!")) qa-port ~@qa-args))]
    {:test-vars [test-var]
     :forms
     [(shape/code
       (defspec ~(symbol test-var) ~generative-cases
         (prop/for-all ~generator-bindings
           (let [qa-calls (atom [])
                 qa-port ~spy-form
                 qa-actual ~boundary-call]
             (and (= qa-expected qa-actual)
                  (= ~expected-calls @qa-calls)
                  (schema/validate ~out-schema qa-actual))))))]
     :manifest
     [(entry ctx :test/integration test-var :test.check generative-cases
             [boundary-qn core-qn port-qn schema-generator-qn schema-validate-qn]
             [boundary-anchor core-anchor port-anchor schema-anchor])]}))

(defmethod facet-requires :qa/integration
  [_]
  [{:ns "clojure.test.check.clojure-test" :refer ["defspec"]}
   {:ns "clojure.test.check.properties" :as "prop"}
   {:ns "?base-ns.boundary" :as "boundary"}
   {:ns "?base-ns.port" :as "port"}
   {:ns "?base-ns.schema" :as "schema"}])

(let [ordered (set facet-order)
      emitting (set (keys (methods qa-facet)))
      requiring (set (keys (methods facet-requires)))]
  (when-not (= ordered emitting requiring)
    (throw (ex-info "facet registry disagreement"
                    {:facet-order ordered
                     :qa-facet emitting
                     :facet-requires requiring}))))
