;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.contract
  "Contract provenance: the KIND of evidence a machine-checkable contract
   carries, and the strongest certificate tier that kind may discharge.

   A contract installed by the algebra records its provenance in the malli
   PROPERTIES of the function schema it emits, so the record survives into
   `malli.core/function-schemas` and is readable again at sampling time.

   Evidence kinds, and the strongest tier each may discharge:

     :declared          written by a human or an admitted action  -> :proof
     :inferred-runtime  provided from N observed argument samples -> :structural
     :inferred-static   provided from destructuring / literals    -> :none

   A registered schema carrying no provenance properties reads as :declared.

   PURE. Renders forms and computes caps; installs nothing."
  (:require [hive-carto.cartography.verify.certificate :as certificate]
            [hive-spi.schema.typed :as typed]
            [malli.core :as m]))

(def evidence-kinds
  "Closed set of provenance kinds an installed contract may declare."
  #{:declared :inferred-runtime :inferred-static})

(def max-discharge-tier
  "Evidence kind -> the strongest certificate tier evidence of that kind may
   discharge. Total over `evidence-kinds`."
  {:declared         :proof
   :inferred-runtime :structural
   :inferred-static  :none})

(def Provenance
  "How a contract's schema was obtained, and against which world."
  [:map {:closed true}
   [:provenance/kind (into [:enum] (sort evidence-kinds))]
   [:provenance/samples {:optional true} [:int {:min 0}]]
   [:provenance/world-hash {:optional true} [:string {:min 1}]]
   [:provenance/source {:optional true} [:string {:min 1}]]])

(def ^:private provenance-valid? (m/validator Provenance))

(defn provenance?
  "Total predicate over `Provenance`."
  [x]
  (boolean (provenance-valid? x)))

(defn declared
  "Provenance of a contract a human wrote."
  []
  {:provenance/kind :declared})

(defn inferred-runtime
  "Provenance of a contract provided from `samples` observed argument values.
   `world-hash` names the world they were observed in; omitted when unknown."
  ([samples] (inferred-runtime samples nil))
  ([samples world-hash]
   (cond-> {:provenance/kind :inferred-runtime
            :provenance/samples (max 0 (long (or samples 0)))}
     (and (string? world-hash) (seq world-hash))
     (assoc :provenance/world-hash world-hash))))

(defn inferred-static
  "Provenance of a contract provided from source shape rather than values."
  [source]
  (cond-> {:provenance/kind :inferred-static}
    (and (string? source) (seq source)) (assoc :provenance/source source)))

(defn kind-of
  "The provenance kind of `provenance`. Anything unrecognised reads as the
   weakest kind, never as :declared."
  [provenance]
  (let [k (:provenance/kind provenance)]
    (if (contains? evidence-kinds k) k :inferred-static)))

(defn provenance-props
  "The provenance key subset of `m`, or nil when it declares no kind."
  [m]
  (let [p (into {}
                (filter (fn [[k _]] (and (keyword? k) (= "provenance" (namespace k)))))
                m)]
    (when (contains? evidence-kinds (:provenance/kind p)) p)))

(defn provenance-of
  "Provenance recorded in a registered function `schema`'s properties. A schema
   carrying none reads as :declared."
  [schema]
  (or (provenance-props (m/properties schema))
      (declared)))

(defn cap-tier
  "The weaker of `tier` and the strongest tier `provenance` may discharge."
  [tier provenance]
  (certificate/meet-tier tier (max-discharge-tier (kind-of provenance))))

(defn weakest
  "The provenance with the LOWEST discharge ceiling among `provenances` — a
   verdict is only as strong as the weakest evidence behind it. nil for an
   empty seq: no evidence kind means no cap to apply. Deterministic on ties."
  [provenances]
  (->> (remove nil? provenances)
       (sort-by (juxt #(long (certificate/tier-rank (max-discharge-tier (kind-of %))))
                      #(str (kind-of %))
                      #(long (or (:provenance/samples %) 0))))
       first))

(defn cap-certificate
  "Cap `cert`'s tier by the evidence kind behind it, recording the provenance
   that did the capping. The verdict is never altered, only the strength."
  [cert provenance]
  (let [capped (cap-tier (:tier cert) provenance)]
    (-> cert
        (assoc :tier capped)
        (assoc-in [:evidence :contract/provenance] provenance))))

(defn schema-parts
  "`[input-schema output-schema]` of a `[:=> ...]` function schema, tolerating a
   properties map. nil when `schema` is not that shape."
  [schema]
  (when (and (vector? schema) (= :=> (first schema)))
    (let [tail (if (map? (second schema)) (drop 2 schema) (rest schema))]
      (when (= 2 (count tail)) (vec tail)))))

(def weak-argument-schemas
  "Argument schemas that admit every value, or every value but nil, and so
   pin no input shape a generator could aim at."
  #{:any :some})

(defn- schema-form
  "`schema` as a vector form, whether it arrives as one or as a compiled malli
   Schema. nil when it is neither."
  [schema]
  (cond
    (vector? schema)   schema
    (m/schema? schema) (m/form schema)
    :else              nil))

(defn argument-schemas
  "Argument-position schemas of `schema`, a `[:=> [:cat a b ...] Out]` function
   schema in either form or compiled shape. Tolerates a properties map on
   either the `:=>` or the `:cat`. nil when `schema` is not that shape; `[]`
   for a declared zero-arity."
  [schema]
  (when-let [[input _] (some-> (schema-form schema) schema-parts)]
    (when (and (vector? input) (= :cat (first input)))
      (vec (if (map? (second input)) (drop 2 input) (rest input))))))

(defn argument-saturation
  "Fraction of `schema`'s argument positions drawn from `weak-argument-schemas`,
   in [0.0 1.0]. nil when there is no argument position to measure — an
   unmeasurable schema is never reported as saturated."
  [schema]
  (when-let [args (argument-schemas schema)]
    (when (seq args)
      (double (/ (count (filter weak-argument-schemas args))
                 (count args))))))

(defn any-saturated?
  "True when EVERY argument position of `schema` is weak. Such a contract
   records arity and a return shape and nothing about its inputs. False for a
   zero-arity contract and for anything that is not a function schema."
  [schema]
  (= 1.0 (argument-saturation schema)))

(def saturated-max-discharge-tier
  "The strongest certificate tier an `any-saturated?` contract may discharge."
  :none)

(defn cap-tier-by-shape
  "The weaker of `tier` and the strongest tier `schema`'s own SHAPE may
   discharge. Unsaturated and unmeasurable schemas leave `tier` untouched."
  [tier schema]
  (if (any-saturated? schema)
    (certificate/meet-tier tier saturated-max-discharge-tier)
    tier))

(defn with-provenance
  "`schema` with `provenance` merged into its properties. A :declared contract
   carries no properties. nil when `schema` is not a `[:=> ...]` shape."
  [schema provenance]
  (when-let [[input output] (schema-parts schema)]
    (if (= :declared (kind-of provenance))
      [:=> input output]
      [:=> (merge (when (map? (second schema)) (second schema)) provenance)
       input output])))

(defn contract-form
  "`(malli.core/=> subject <schema>)` as a FORM: the installable contract,
   carrying `provenance` in the function schema's properties.
   nil when `schema` is not a `[:=> input output]` shape."
  [subject schema provenance]
  (when-let [[input output] (schema-parts schema)]
    (if (= :declared (kind-of provenance))
      (typed/=>-form (symbol subject) input output)
      (list 'malli.core/=> (symbol subject)
            (with-provenance schema provenance)))))

(defn contract-text
  "Source text of `contract-form`, or nil when it does not render."
  [subject schema provenance]
  (some-> (contract-form subject schema provenance) pr-str))

(def ^:private Tier
  "A certificate tier: one rung of `certificate/tier-rank`."
  (into [:enum] (sort (keys certificate/tier-rank))))

(def ^:private FnSchemaForm
  "A `[:=> input output]` function-schema FORM, optionally with properties.
   Generates from a few concrete shapes so the renderers reach their real
   branch."
  [:and {:gen/elements [[:=> [:cat :int] :int]
                        [:=> [:cat :string :any] [:maybe :string]]
                        [:=> {:doc "d"} [:cat] :boolean]]}
   [:vector :any] [:fn (fn [v] (= :=> (first v)))]])

(m/=> inferred-runtime [:function
                        [:=> [:cat [:maybe :int]] Provenance]
                        [:=> [:cat [:maybe :int] [:maybe :string]] Provenance]])
(m/=> inferred-static [:=> [:cat [:maybe :string]] Provenance])
(m/=> provenance-props [:=> [:cat [:maybe :map]] [:maybe :map]])
(m/=> provenance-of [:=> [:cat [:or FnSchemaForm [:fn {:gen/elements [(m/schema [:=> [:cat :int] :int])]} m/schema?]]] :map])
(m/=> cap-tier [:=> [:cat [:maybe Tier] [:maybe :map]] [:maybe Tier]])
(m/=> weakest [:=> [:cat [:sequential [:maybe Provenance]]] [:maybe Provenance]])
(m/=> cap-certificate [:=> [:cat [:map [:tier {:optional true} [:maybe Tier]]] [:maybe :map]]
                       [:map [:tier [:maybe Tier]] [:evidence [:map [:contract/provenance [:maybe :map]]]]]])
(m/=> with-provenance [:=> [:cat :any [:maybe :map]] [:maybe FnSchemaForm]])
(m/=> contract-form [:=> [:cat :string :any [:maybe :map]] [:maybe [:fn {:gen/elements [(list 'malli.core/=> 'a/b [:=> [:cat :int] :int])]} seq?]]])

(m/=> provenance? [:=> [:cat :any] :boolean])
(m/=> declared [:=> [:cat] Provenance])
(m/=> kind-of [:=> [:cat [:maybe :map]] (into [:enum] (sort evidence-kinds))])
(m/=> schema-parts [:=> [:cat :any] [:maybe [:vector :any]]])
(m/=> contract-text [:=> [:cat :string :any [:maybe :map]] [:maybe :string]])

(m/=> argument-schemas [:=> [:cat :any] [:maybe [:vector :any]]])
(m/=> argument-saturation [:=> [:cat :any] [:maybe [:double {:min 0.0 :max 1.0}]]])
(m/=> any-saturated? [:=> [:cat :any] :boolean])
(m/=> cap-tier-by-shape
      [:=> [:cat (into [:enum] (sort (keys certificate/tier-rank))) :any]
       (into [:enum] (sort (keys certificate/tier-rank)))])
