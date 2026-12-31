(ns hive-carto.cartography.formulas.emit.qa.ctx
  "Per-method QA emission context: the names, symbols, sub-forms and sample
   values QA facets consume."
  (:require [hive-carto.cartography.formulas.emit.names :as names]
            [hive-carto.cartography.formulas.emit.qa.schema :as qa-schema]
            [hive-carto.cartography.formulas.emit.registry-plan :as rplan]
            [hive-shape.emit.code :as shape]
            [malli.core :as m]))

(declare spy-form method-ctx)

(defn- spy-impl
  "One reify method body: the target records its call, others throw."
  [mname qa-args call-entry candidate]
  (let [target? (= mname (:name candidate))
        candidate-args
        (if target?
          qa-args
          (mapv #(symbol (str "qa-unused-"
                              (names/camel->kebab (str (:name candidate)))
                              "-" %))
                (range (count (:args candidate)))))]
    (if target?
      (shape/code
       (~(:name candidate) [_ ~@candidate-args]
        (swap! qa-calls conj ~call-entry)
        qa-expected))
      (shape/code
       (~(:name candidate) [_ ~@candidate-args]
        (throw (ex-info "unexpected-spy-method"
                        {:expected ~(list 'quote mname)
                         :actual ~(list 'quote (:name candidate))})))))))

(defn spy-form
  "reify of the port recording calls to `mname` and rejecting every other method."
  [bindings names mname qa-args call-entry]
  (shape/code
   (reify ~(symbol "port" (:port-sym names))
     ~@(map #(spy-impl mname qa-args call-entry %) (:methods bindings)))))

(defn method-ctx
  "Emission context for one method: the qualified names and file anchors the
   manifest cites, plus the symbols, sub-forms and sample values the emitted
   forms embed."
  [bindings names registry-plan method]
  (let [base-ns    (:base-ns names)
        mname      (:name method)
        mname-str  (str mname)
        args       (vec (:args method))
        in-forms   (names/method-in-forms method)
        out-schema (:out-schema method)
        qa-args    (mapv #(symbol (str "qa-arg-" %)) (range (count args)))
        call-entry (into [(names/method-kw method)] qa-args)
        core-sym   (symbol "core" mname-str)
        anchor     (fn [suffix]
                     (str "file:" (:src-dir names) "/" (:base-path names) "/" suffix))
        schema-qn  (fn [var-name] (str base-ns ".schema/" var-name))]
    {:bindings           bindings
     :names              names
     :registry-plan      registry-plan
     :base-ns            base-ns
     :mname              mname
     :mname-str          mname-str
     :args               args
     :no-args?           (empty? args)
     :in-forms           in-forms
     :out-schema         out-schema
     :qa-args            qa-args
     :expected-calls     [call-entry]
     :spy-form           (spy-form bindings names mname qa-args call-entry)
     :core-call          (shape/code (~core-sym qa-port ~@qa-args))
     :generator-bindings (into ['qa-expected (shape/code (schema/generator ~out-schema))]
                               (mapcat (fn [arg schema-form]
                                         [arg (shape/code (schema/generator ~schema-form))])
                                       qa-args in-forms))
     :fixed-out          (rplan/gen-value registry-plan out-schema)
     :fixed-args         (mapv #(rplan/gen-value registry-plan %) in-forms)
     :test-ns            (str base-ns ".core-test")
     :core-qn            (str base-ns ".core/" mname)
     :port-qn            (str base-ns ".port/" mname)
     :boundary-qn        (str base-ns ".boundary/" mname "!")
     :memory-factory-qn  (str base-ns ".adapters.in-memory/make-in-memory")
     :core-anchor        (anchor "core.clj")
     :port-anchor        (anchor "port.clj")
     :schema-anchor      (anchor "schema.cljc")
     :memory-anchor      (anchor "adapters/in_memory.clj")
     :boundary-anchor    (anchor "boundary.clj")
     :schema-schema-qn    (schema-qn "schema")
     :schema-validate-qn  (schema-qn "validate")
     :schema-generator-qn (schema-qn "generator")
     :port-schema-qn      (schema-qn "port-schema")}))

(m/=> method-ctx [:=> [:cat :map :map :map :map] qa-schema/QaCtx])
