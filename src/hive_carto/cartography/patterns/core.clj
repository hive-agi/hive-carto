;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.patterns.core
  "Registry for the named-pattern library: one house rule, one key, one answer,
   reachable identically from the REPL and from the MCP surface.

   The registry holds DEFINITIONS only. Which engine answers a definition is
   decided by `run-kind`, a multimethod — a new kind is a new method, never an
   edit here. Kind methods live in `patterns.kinds`; the shipped library lives
   in `patterns.builtin`.

   Mirrors `cartography.recipes.core`, which is the same shape for refactor
   recipes."
  (:require [hive-carto.cartography.patterns.schema :as schema]
            [malli.core :as m]))

;; =============================================================================
;; Registry
;; =============================================================================

(defonce ^:private patterns
  (atom {}))

(defn register!
  "Register (or replace) a pattern under key `k` (keyword or string).

   The entry is normalized — :key from `k`, :name defaulting to (name k),
   :description to \"\", :tags to [] — and then validated against
   `schema/Pattern`. Returns the normalized entry that was stored.

   Throws ex-info {:type ::malformed} when the entry does not conform."
  [k entry]
  (let [kw    (keyword (name (if (string? k) (keyword k) k)))
        norm  (-> entry
                  (assoc :key kw)
                  (update :name #(or % (name kw)))
                  (update :description #(or % ""))
                  (update :tags #(vec (or % []))))]
    (when-not (schema/valid-pattern? norm)
      (throw (ex-info (str "Malformed pattern entry: " kw)
                      {:type    ::malformed
                       :key     kw
                       :explain (m/form (:schema (schema/explain-pattern-entry norm)))
                       :errors  (:errors (schema/explain-pattern-entry norm))})))
    (swap! patterns assoc kw norm)
    norm))

(defn unregister!
  "Remove a pattern from the registry."
  [k]
  (let [kw (keyword (name (if (string? k) (keyword k) k)))]
    (swap! patterns dissoc kw)
    kw))

(defn reset-registry!
  "Wipe the pattern registry. Test-only."
  []
  (reset! patterns {}))

(defn get-pattern
  "Look up a pattern entry by key (keyword or string).

   String lookup matches both the keyword form and the entry's :name, so a
   stringy MCP argument like \"silent-catch\" resolves cleanly."
  [k]
  (when k
    (let [kw (keyword (name (if (string? k) (keyword k) k)))]
      (or (get @patterns kw)
          (when (string? k)
            (first (filter #(= k (:name %)) (vals @patterns))))))))

(defn list-patterns
  "Sorted vector of `schema/PatternSummary` for every registered pattern.
   Stable order keyed by :name — the listing must not shuffle between calls."
  []
  (->> (vals @patterns)
       (map #(select-keys % [:key :name :description :kind :tags]))
       (sort-by :name)
       vec))

(defn known-keys
  "Set of registered pattern keys — for help text and unknown-key errors."
  []
  (set (keys @patterns)))

;; =============================================================================
;; Dispatch — open by construction
;; =============================================================================

(defmulti run-kind
  "Answer a pattern entry against `opts` (at minimum {:scope s}).

   Dispatches on the entry's :kind. Returns a vector of `schema/PatternHit`.
   Extension point: a new engine is `(defmethod run-kind :my-kind [entry opts] ...)`,
   which is why :kind is a bare keyword and not an enum."
  (fn [entry _opts] (:kind entry)))

(defmethod run-kind :default
  [entry _opts]
  (throw (ex-info (str "No engine registered for pattern kind: " (:kind entry))
                  {:type  ::unknown-kind
                   :kind  (:kind entry)
                   :key   (:key entry)
                   :known (vec (sort (keys (methods run-kind))))})))

(defn run-pattern
  "Run the registered pattern `k` against `opts` and return a `schema/PatternRun`.

   Whatever the kind's method attached as metadata (how many hits it scanned,
   how many it dropped as self-definitions) is lifted onto the run map: a
   filtered count that does not say what it filtered reads as a total.

   Throws ex-info {:type ::unknown-pattern} when `k` is not registered; the
   kind's own method owns every other failure mode."
  [k opts]
  (if-let [entry (get-pattern k)]
    (let [hits (run-kind entry opts)]
      (merge {:pattern     (:key entry)
              :kind        (:kind entry)
              :name        (:name entry)
              :description (:description entry)
              :scope       (str (:scope opts))
              :count       (count hits)
              :hits        (vec hits)}
             (meta hits)))
    (throw (ex-info (str "Unknown pattern: " k)
                    {:type      ::unknown-pattern
                     :key       k
                     :available (vec (sort (known-keys)))}))))
