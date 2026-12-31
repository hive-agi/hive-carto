(ns hive-carto.cartography.types.registry
  "The OPEN, ORDERED registry of type dialects, and the fold that classifies
   one candidate through it.

   ORDER is precedence: `classify` takes the FIRST dialect that answers, so a
   specific notation must be registered ahead of a general one. Registering an
   id that is already present REPLACES it in place, keeping its position.

   Entries are stored as `{:id kw :dialect impl}` and every read of an id uses
   the stored `:id`, never a protocol call on the stored instance. A hot reload
   re-defines the protocol and leaves instances behind that satisfy nothing;
   asking such an instance for its own id fails the very call that would have
   repaired it. `install!` drops those entries before registering fresh ones."
  (:require [malli.core :as m]
            [hive-carto.cartography.types.ports :as ports]
            [hive-carto.cartography.types.schema :as schema]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private valid-fact? (m/validator schema/TypeFact))

(defonce ^:private dialects
  (atom []))

(defn- upsert
  "Replace the entry for `id` in place, or append it. Pure."
  [v id dialect]
  (if-let [i (first (keep-indexed (fn [i e] (when (= id (:id e)) i)) v))]
    (assoc v i {:id id :dialect dialect})
    (conj v {:id id :dialect dialect})))

(defn register!
  "Add or replace dialect `d` under its own `dialect-id`. Returns the id."
  [d]
  (let [id (ports/dialect-id d)]
    (swap! dialects upsert id d)
    id))

(defn register-first!
  "Register `d` at the FRONT of the chain, ahead of everything installed.

   `register!` appends, which is right for a dialect that adds a notation
   nobody else claims. It is WRONG for one that must OVERRIDE a built-in: the
   fold takes the first answer, so an appended dialect never sees a candidate
   an earlier one already claimed. Without this an extension could only ever
   add, never refine, which is not an open registry.

   Re-registering an id MOVES it to the front. Returns the id."
  [d]
  (let [id (ports/dialect-id d)]
    (swap! dialects
           (fn [v] (into [{:id id :dialect d}] (remove #(= id (:id %))) v)))
    id))

(defn deregister!
  "Remove the dialect registered under `id`. Returns the remaining ids."
  [id]
  (swap! dialects (fn [v] (vec (remove #(= id (:id %)) v))))
  (mapv :id @dialects))

(defn registered
  "Registered dialect ids, in precedence order."
  []
  (mapv :id @dialects))

(defn install!
  "Install `ds` as the dialect chain, in order.

   Drops every entry whose stored instance no longer satisfies ITypeDialect
   before registering, so a reload that re-defined the protocol repairs itself
   instead of leaving a chain that throws on its first candidate. Returns
   `registered`."
  [ds]
  (swap! dialects
         (fn [v] (vec (filter #(satisfies? ports/ITypeDialect (:dialect %)) v))))
  (run! register! ds)
  (mapv :id @dialects))

(defn classify*
  "Fold the chain over `candidate`.

   Returns `{:fact TypeFact|nil :dialect id|nil :rejected [{:dialect :reason}]}`.

   A dialect that THROWS or answers a malformed fact is recorded in :rejected
   and the fold continues — one broken dialect costs its own answer, never the
   whole classification. Both are contract violations (see ITypeDialect), so
   they are reported rather than swallowed."
  [candidate]
  (loop [entries @dialects
         rejected []]
    (if-let [{:keys [id dialect]} (first entries)]
      (let [outcome (try
                      (let [f (ports/recognize dialect candidate)]
                        (cond (nil? f)        :abstain
                              (valid-fact? f) f
                              :else           :malformed))
                      (catch Exception _ :threw))]
        (if (map? outcome)
          {:fact outcome :dialect id :rejected rejected}
          (recur (rest entries)
                 (cond-> rejected
                   (not= :abstain outcome) (conj {:dialect id :reason outcome})))))
      {:fact nil :dialect nil :rejected rejected})))

(defn classify
  "candidate -> the first TypeFact the chain answers, or nil."
  [candidate]
  (:fact (classify* candidate)))
