;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.emit.schema-registry
  "Form-builders for the :schema/register-all renderer — the value-object
   schema-registry namespace emitted by the dip-port / multi-dispatch formulas.
   Each builder returns emitted-form DATA (shape/code templates); the
   emit/emit-form :schema/register-all method composes them in order. Pure, no IO."
  (:require [hive-carto.cartography.formulas.emit.names :as names]
            [hive-shape.emit.code :as shape]))

(defn core-forms
  "The six always-present value-object registry forms: the schemas array-map
   (in load order), the dependency map, the load-order vector, the composite
   registry, and the private schema/generator accessors over it."
  [{:keys [load-order schemas dependencies]}]
  (let [deps (into (sorted-map)
                   (map (fn [[schema-key refs]]
                          [schema-key (into (sorted-set) refs)]))
                   dependencies)]
    [(shape/code
      (def value-object-schemas
        ~(cons 'array-map
               (mapcat (fn [k] [k (get schemas k)]) load-order))))
     (shape/code (def value-object-dependencies ~deps))
     (shape/code (def value-object-load-order ~(vec load-order)))
     (shape/code
      (def value-object-registry
        (mr/composite-registry
         (m/default-schemas)
         value-object-schemas)))
     (shape/code
      (defn- value-object-schema
        [form]
        (m/schema form {:registry value-object-registry})))
     (shape/code
      (defn- value-object-generator
        [form]
        (mg/generator (value-object-schema form))))]))

(defn port-forms
  "The dip-port pair: a `generated-port` reify that reads each method's return
   value from a seed map, and its :fn `port-schema` whose generator fmaps that
   reify over a generated seed. Emitted only when the formula binds :port-name."
  [port-sym methods]
  (let [seed-form (into [:map]
                        (map (fn [method]
                               [(names/method-kw method) (:out-schema method)]))
                        methods)
        reify-impl
        (fn [method]
          (shape/code
           (~(:name method) [_ ~@(:args method)]
            (get seed ~(names/method-kw method)))))]
    [(shape/code
      (defn- generated-port
        [seed]
        (reify ~port-sym
          ~@(map reify-impl methods))))
     (shape/code
      (def port-schema
        (value-object-schema
         [:fn
          {:gen/gen (gen/fmap generated-port
                              (value-object-generator ~seed-form))}
          (fn [value] (satisfies? ~port-sym value))])))]))

(defn registry-form
  "The public `registry` def: the value-object registry, plus the port schema
   under its key when this is a dip-port formula."
  [port? port-kw]
  (if port?
    (shape/code
     (def registry
       (mr/composite-registry
        value-object-registry
        {~port-kw port-schema})))
    (shape/code (def registry value-object-registry))))

(def api-forms
  "The four always-present public accessors over `registry`: schema, validate,
   generator, generate."
  [(shape/code (defn schema [form] (m/schema form {:registry registry})))
   (shape/code
    (defn validate
      [form value]
      (m/validate form value {:registry registry})))
   (shape/code (defn generator [form] (mg/generator (schema form))))
   (shape/code
    (defn generate
      ([form] (mg/generate (schema form)))
      ([form options] (mg/generate (schema form) options))))])

(def base-requires
  "Malli requires every emitted registry ns needs."
  [{:ns "malli.core" :as "m"}
   {:ns "malli.generator" :as "mg"}
   {:ns "malli.registry" :as "mr"}])

(def port-requires
  "Extra requires the dip-port branch needs: the generated port ns and gen."
  [{:ns "?base-ns.port" :as "port"}
   {:ns "clojure.test.check.generators" :as "gen"}])
