;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.param-coerce
  "The wire boundary for schema-typed params: collections, scalars, objects.

   A forwarding host stringifies a collection param on its way in: `:ops`
   arrives as \"[{...}]\" rather than as a vector. Every carto command is
   reachable through such a host, so this is a property of the WIRE, not of
   any one command. Params a client's compact tool schema does not list are
   stringified the same way: `:target-line` arrives as \"18\", `:preview?` as
   \"false\", `:line-range` as JSON text.

   Two things make it worth solving once, here, rather than per handler.
   First, the miss is usually SILENT: a handler destructuring `:key-path`
   sees a string, fails its own vector check, and falls through to the
   whole-document branch, reporting success while answering a different
   question. Second, `handlers.common/normalize-params` already establishes
   the shape of the fix one layer down, for the same reason: a param the
   schema advertises and the handler drops is worse than no param.

   WHICH params are coerced is DERIVED from the published op-schemas, never
   listed here. A param qualifies when its schema admits an array and does
   NOT admit a bare string at the top level. The second half is load-bearing:
   `:select` accepts a plain string as a legitimate value, and decoding it
   would turn the single path \"count\" into a symbol. `:ops` is coerced: its
   published shape is array-only (refactor-tx rejects a string), and multi's
   bare command string is safe because it never opens as a collection.

   The scalar leg is derived the same way (`scalar-kind`): integer, number
   and boolean params read their TEXT spelling as that type, and an
   object-only param reads map text. Text that does not read as the kind is
   left in place for the handler to report.

   Resolved per call rather than captured at load: op-schemas is an open
   registry an addon may extend after this namespace is loaded, so a frozen
   set would silently stop covering it. The derivation is memoized on the
   properties map itself, so it recomputes exactly when the registry changes."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-carto.cartography.handlers.multi.op :as op]
            [hive-carto.cartography.op-schemas :as op-schemas]))

;; =============================================================================
;; Schema reading
;; =============================================================================

(defn- admits-array?
  "Does this JSON-schema fragment mention an array ANYWHERE? Pure."
  [schema]
  (let [found (volatile! false)]
    (walk/postwalk
     (fn [x]
       (when (and (map? x) (= "array" (str (:type x)))) (vreset! found true))
       x)
     schema)
    @found))

(defn- top-level-alternatives
  "The alternatives a param may take, flattening :oneOf / :anyOf but NEVER
   descending into :items. Pure.

   Not descending is the whole point: `[:maybe [:sequential :string]]` renders
   with \"string\" inside :items, and reading that as a bare-string alternative
   would exempt every string-element collection from coercion."
  [schema]
  (if (and (map? schema) (or (:oneOf schema) (:anyOf schema)))
    (mapcat top-level-alternatives (concat (:oneOf schema) (:anyOf schema)))
    [schema]))

(defn- admits-bare-string?
  "Does some top-level alternative accept a plain, non-collection string? Pure."
  [schema]
  (boolean
   (some (fn [alt] (and (map? alt) (= "string" (str (:type alt))) (nil? (:items alt))))
         (top-level-alternatives schema))))

(defn- derive-targets
  "properties -> #{param-key} to coerce. Pure."
  [properties]
  (into #{}
        (keep (fn [[k schema]]
                (when (and (admits-array? schema)
                           (not (admits-bare-string? schema)))
                  k)))
        properties))

(def ^:private derive-targets-memo (memoize derive-targets))

(defn collection-params
  "The param keys whose declared schema is collection-only.

   Reads the LIVE properties, so a schema registered after load is covered."
  []
  (derive-targets-memo (op-schemas/input-properties)))

;; =============================================================================
;; Coercion
;; =============================================================================

(defn collection-text?
  "Does this string OPEN as a collection literal? Pure and total.

   The conservative gate: only text that already looks like a collection is
   offered to the decoder. Without it a bare \"src\" on a vector-typed param
   would read as a symbol and be silently substituted for the caller's
   mistake, turning a validation error into wrong data."
  [s]
  (boolean
   (when (string? s)
     (when-let [c (first (str/triml s))]
       (contains? #{\[ \{ \(} c)))))

(defn coerce-collection-params
  "params -> params, with collection-typed params read from source text.

   Total: a param that is absent, already realized, not collection-shaped, or
   unreadable by every decoder is returned UNTOUCHED. Leaving an unreadable
   value in place is deliberate; the handler's own validation then reports it,
   rather than this layer inventing a second error vocabulary for it."
  [params]
  (if-not (map? params)
    params
    (let [targets (collection-params)]
      (reduce-kv
       (fn [acc k v]
         (if (and (contains? targets k) (collection-text? v))
           (if-let [decoded (op/decode-text v)]
             (assoc acc k (:ok decoded))
             acc)
           acc))
       params
       params))))

(defn scalar-kind
  "The scalar wire kind a param's JSON schema declares, or nil. Pure.

   Reads the non-null top-level alternatives. Exactly one typed alternative,
   optionally beside a string one, names the kind: integer -> :int, number
   (with or without integer) -> :number, boolean -> :bool. A string
   alternative beside a number or boolean exists only to admit the wire
   spelling, so numeric or boolean TEXT is read as that kind; other text is
   left alone. :object requires object to be the ONLY alternative: an object
   param that also admits a string may legitimately carry source text."
  [schema]
  (let [types (into #{}
                    (comp (map #(when (map? %) (str (:type %))))
                          (remove #{"null"}))
                    (top-level-alternatives schema))
        typed (disj types "string")]
    (cond
      (= typed #{"integer"})                                   :int
      (and (contains? typed "number")
           (every? #{"number" "integer"} typed))               :number
      (= typed #{"boolean"})                                   :bool
      (and (= typed #{"object"}) (not (contains? types "string"))) :object
      :else                                                    nil)))

(defn- derive-scalar-targets
  "properties -> {param-key kind} for every param `scalar-kind` names. Pure."
  [properties]
  (into {}
        (keep (fn [[k schema]]
                (when-let [kind (scalar-kind schema)]
                  [k kind])))
        properties))

(def ^:private derive-scalar-targets-memo (memoize derive-scalar-targets))

(defn scalar-params
  "{param-key kind} for every param whose declared schema is one scalar or
   object type. Reads the LIVE properties, so a schema registered after load
   is covered."
  []
  (derive-scalar-targets-memo (op-schemas/input-properties)))

(defn coerce-scalar
  "kind x value -> the value read as that kind. Pure and total.

   :int reads integer text, :number integer or finite decimal text, :bool
   \"true\"/\"false\" (any case), :object map text (EDN or JSON). A non-string
   value, or text that does not read as the kind, is returned UNTOUCHED for
   the handler to accept or reject."
  [kind v]
  (if-not (string? v)
    v
    (let [s (str/trim v)]
      (case kind
        :int    (if-let [n (parse-long s)] n v)
        :number (if-let [n (parse-long s)]
                  n
                  (let [d (parse-double s)]
                    (if (and d (Double/isFinite d)) d v)))
        :bool   (case (str/lower-case s)
                  "true"  true
                  "false" false
                  v)
        :object (let [decoded (when (str/starts-with? s "{") (op/decode-text s))]
                  (if (map? (:ok decoded)) (:ok decoded) v))
        v))))

(defn coerce-scalar-params
  "params -> params, with every `scalar-params` param read as its kind.
   Total: absent, already-typed and unreadable values are returned untouched."
  [params]
  (if-not (map? params)
    params
    (let [targets (scalar-params)]
      (reduce-kv
       (fn [acc k v]
         (if-let [kind (get targets k)]
           (assoc acc k (coerce-scalar kind v))
           acc))
       params
       params))))

(defn coerce-wire-params
  "params -> params with every schema-typed param read from its wire text:
   collections first, then scalars and objects. Total, like both legs."
  [params]
  (-> params coerce-collection-params coerce-scalar-params))
