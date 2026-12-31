(ns hive-carto.cartography.detectors.defop
  "Schema-driven carto detector definition — the hive-knowledge leg of the malli
   macro layer. `defcarto-op` registers a detector whose run-fn coerces+validates
   its params against ONE registered malli schema-key before the body runs, and
   carries the schema's malli -> JSON-Schema projection as :input-schema for the
   MCP surface. Declare the op's arg schema once; its runtime guard and its
   advertised shape are both derived. Registers through
   hive-carto.cartography.detectors.core/register!."
  (:require [malli.core :as m]
            [hive-spi.schema.derive :as derive]
            [hive-carto.cartography.detectors.core :as det]))

(defn schema->detector
  "Detector entry projected from a registered malli `schema-key`: :run-fn wraps
   `run-fn` to coerce+validate its params against the schema first — an invalid
   call throws ex-info {:error :schema/invalid ...} before the body runs — and
   :input-schema carries the malli -> JSON-Schema projection. `footprint` is an
   optional cache-dependency map (default {}). Pure: builds the entry, registers
   nothing."
  ([op-name description schema-key run-fn]
   (schema->detector op-name description schema-key run-fn {}))
  ([op-name description schema-key run-fn footprint]
   (let [{:keys [coerce input-schema]} (derive/compile-op schema-key)]
     {:name         op-name
      :description  description
      :input-schema input-schema
      :footprint    footprint
      :run-fn       (fn [params] (run-fn (coerce params)))})))

(defmacro defcarto-op
  "Define + register a carto detector op from ONE registered malli schema-key.

     (defcarto-op :my/op
       {:description \"...\"
        :schema      :my/op-args     ; registered in hive-spi.schema.registry
        :run-fn      (fn [params] ...) ; params arrive coerced + validated
        :footprint   {...}})           ; optional cache-dependency map

   The run-fn is wrapped to coerce+validate against the schema and the detector
   carries the schema's JSON-Schema projection as :input-schema. Emits a load-time
   detectors.core/register! call; returns the normalized entry."
  [op-key {:keys [description schema run-fn footprint]}]
  `(det/register! ~op-key (schema->detector (name ~op-key) ~description ~schema
                                            ~run-fn ~(or footprint {}))))

(m/=> schema->detector
  [:function
   [:=> [:cat :string [:maybe :string] :any ifn?] :map]
   [:=> [:cat :string [:maybe :string] :any ifn? :map] :map]])
