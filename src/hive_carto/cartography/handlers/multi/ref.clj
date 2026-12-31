;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.ref
  "The ref grammar: how one op's param names an earlier op's result. Pure.

   Ref spellings are an ordered RULE CHAIN (`IRefRule`), not a `cond` - the
   house shape for a set that grows. Two rules ship:

     $ref:$<i>[.<dot.path>]   the explicit spelling
     $<i>                     the short spelling, whole payload

   `resolve-in` walks a param map, substitutes every ref, and REFUSES the whole
   map naming the first ref that missed. A ref that cannot resolve is never
   quietly turned into nil."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]))

;; =============================================================================
;; Port
;; =============================================================================

(defprotocol IRefRule
  "One ref spelling.

   LSP contract: `read-ref` returns `{:index int :path string-or-nil}` when this
   rule owns the value, and nil when it does not. It must be TOTAL - any value
   at all may be offered, including non-strings - and must never throw."
  (rule-id [this] "Keyword identifying the spelling, e.g. :explicit.")
  (read-ref [this x] "-> {:index :path} | nil"))

;; =============================================================================
;; Shipped rules
;; =============================================================================

(def ^:private explicit-re #"\$ref:\$(\d+)(?:\.(.*))?")
(def ^:private short-re #"\$(\d+)")

(defrecord ExplicitRefRule []
  IRefRule
  (rule-id [_] :explicit)
  (read-ref [_ x]
    (when (string? x)
      (when-let [[_ i path] (re-matches explicit-re x)]
        {:index (parse-long i) :path (not-empty path)}))))

(defrecord ShortRefRule []
  IRefRule
  (rule-id [_] :short)
  (read-ref [_ x]
    (when (string? x)
      (when-let [[_ i] (re-matches short-re x)]
        {:index (parse-long i) :path nil}))))

;; =============================================================================
;; Chain (open, ordered)
;; =============================================================================

(defonce ^:private rules
  ;; [{:id kw :rule IRefRule}] - the id is stored ALONGSIDE the instance, never
  ;; read back off it, so registry bookkeeping never calls a protocol method on
  ;; an entry left behind by a previous generation of that protocol.
  (atom []))

(defn- upsert
  "Replace the entry with `id` in place, or append it."
  [v id rule]
  (if-let [i (first (keep-indexed (fn [i e] (when (= id (:id e)) i)) v))]
    (assoc v i {:id id :rule rule})
    (conj v {:id id :rule rule})))

(defn register-rule!
  "Append `rule` to the chain, or replace the rule with the same `rule-id` in
   place. Returns the rule-id."
  [rule]
  (let [id (rule-id rule)]
    (swap! rules upsert id rule)
    id))

(defn deregister-rule!
  "Remove the rule registered under `id`. Returns the remaining ids."
  [id]
  (swap! rules (fn [v] (vec (remove #(= id (:id %)) v))))
  (mapv :id @rules))

(defn registered-rules
  "Rule ids, in chain order."
  []
  (mapv :id @rules))

(defn install-default-rules!
  "Seed, or re-seed, the shipped rules. Called unconditionally on namespace
   LOAD.

   A hot reload re-mints the protocol and the record classes, so an instance
   held in the registry across it satisfies neither. Entries that no longer
   satisfy the CURRENT protocol are dropped first - including a third-party
   rule whose own namespace has not been reloaded yet, which would otherwise
   throw on the next lookup - and the shipped rules are then re-registered by
   id, keeping their positions."
  []
  (swap! rules (fn [v] (vec (filter #(satisfies? IRefRule (:rule %)) v))))
  (run! register-rule! [(->ExplicitRefRule) (->ShortRefRule)])
  (registered-rules))

(install-default-rules!)

(defn parse
  "First chain hit for `x`, or nil."
  [x]
  (some (fn [{:keys [rule]}] (read-ref rule x)) @rules))

(defn ref?
  "True when any rule owns `x`."
  [x]
  (some? (parse x)))

;; =============================================================================
;; Resolution
;; =============================================================================

(def miss
  "Sentinel for a path segment that did not resolve. Distinct from nil, which
   is a legitimate payload value."
  ::miss)

(defn path-get
  "Walk a dot-separated path into a decoded payload. A numeric segment indexes
   a sequential; any other segment is a keyword lookup. -> value | `miss`."
  [data path]
  (if (str/blank? path)
    data
    (reduce (fn [acc seg]
              (cond
                (or (nil? acc) (= miss acc))
                (reduced miss)

                (re-matches #"\d+" seg)
                (if (sequential? acc)
                  (let [v (vec acc) i (parse-long seg)]
                    (if (< i (count v)) (nth v i) miss))
                  miss)

                (map? acc)
                (let [k (keyword seg)]
                  (if (contains? acc k) (get acc k) miss))

                :else miss))
            data
            (str/split path #"\."))))

(defn resolve-in
  "Substitute every ref in `params` from `prior` - the op rows collected so
   far, in op order, each carrying its decoded `:result`.

   -> {:params m} or {:error prose} naming the first ref that missed."
  [params prior]
  (let [missed (volatile! nil)
        out    (walk/postwalk
                (fn [x]
                  (if-let [{:keys [index path]} (parse x)]
                    (let [row (nth prior index nil)
                          v   (if (nil? row) miss (path-get (:result row) path))]
                      (if (= miss v)
                        (do (when-not @missed (vreset! missed x)) nil)
                        v))
                    x))
                params)]
    (if-let [m @missed]
      {:error (str "unresolved ref " (pr-str m)
                   ". A ref names an EARLIER op by index ($0 is the first) and "
                   "a dot-path into its decoded payload. Spellings: "
                   (pr-str (registered-rules)))}
      {:params out})))

(defn any-ref?
  "True when any value anywhere inside `params` is a ref."
  [params]
  (boolean (some ref? (tree-seq coll? seq params))))
