;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.rules
  "Smell hydration, validation and formula selection.

   `hydrate` applies the `:kind`-registered hydrator to a smell; a kind with
   no hydrator is unchanged. `select` validates the smell against its
   registered variant, then picks the first rule whose `:when` predicates
   match. The rule's bind-fn produces mode, bindings and facts. A successful
   bind at or above the confidence threshold yields `:auto-select`.

   Both functions use the live registries by default and accept explicit
   tables. `select` takes an options map with the rule chain and tables."
  (:require [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.schema]
            [hive-spi.schema.registry :as reg]))

(def ^:private result-of
  "Result shape for m/=> contracts (registry-free)."
  [:or [:map [:ok :any]] [:map [:error :qualified-keyword]]])

(def default-threshold
  "Confidence at/above which a bound selection auto-applies."
  0.75)

;; =============================================================================
;; Registries (OCP/DIP seams)
;; =============================================================================

(defonce ^:private pred-registry (atom {}))
(defonce ^:private bind-registry (atom {}))
(defonce ^:private rule-registry (atom []))

(defn register-pred!
  "Register `:when` predicate `f` (fn [smell] -> truthy) under keyword `k`."
  [k f]
  (swap! pred-registry assoc k f)
  k)

(defn register-bind!
  "Register bind-fn `f` (fn [smell] -> r/ok bind-out | r/err) under `k`."
  [k f]
  (swap! bind-registry assoc k f)
  k)

(defonce ^:private hydrator-registry (atom {}))

(defn register-hydrator!
  "Set `f` (smell -> smell) as the hydrator for smell `:kind` `k`. Returns `k`."
  [k f]
  (swap! hydrator-registry assoc k f)
  k)

(defn unregister-hydrator!
  "Remove the hydrator for smell `:kind` `k`. Returns `k`."
  [k]
  (swap! hydrator-registry dissoc k)
  k)

(defn hydrate
  "Apply the hydrator for the smell's `:kind`, or return the smell unchanged.
   Uses the live registry by default or an explicit kind->hydrator map."
  ([smell] (hydrate smell @hydrator-registry))
  ([smell hydrator-table]
   (if-let [f (get hydrator-table (:kind smell))]
     (f smell)
     smell)))

(defonce ^:private variant-registry (atom {}))

(defn register-variant!
  "Register the closed `:hive.formula/smell.<kind>` schema key `schema-key`
   as the runtime contract for smells of `:kind` `k`. Returns `k`."
  [k schema-key]
  (swap! variant-registry assoc k schema-key)
  k)

(defn unregister-variant!
  "Drop the variant registered for `:kind` `k`. Returns `k`."
  [k]
  (swap! variant-registry dissoc k)
  k)

(defn variants "Snapshot of the kind->schema-key variant table." [] @variant-registry)

(defn validate-smell
  "nil when `smell` satisfies the schema registered for its `:kind`, or when
   no variant is registered for that kind (an unknown kind is not a violation
   — the gate is opt-in per kind, so a new detector is never blocked by it).
   Otherwise a malli explain map."
  ([smell] (validate-smell smell (variants)))
  ([smell variant-table]
   (when-let [schema-key (get variant-table (:kind smell))]
     (when-let [schema (reg/schema schema-key)]
       (when-not (m/validate schema smell)
         (m/explain schema smell))))))

(defn register-rule!
  "Add a `:hive.formula/rule` row to the chain, idempotent by `:rule/id`:
   replace the first row of that id in place (preserving order) and drop any
   later duplicates, else append. Idempotent under ns reload. Returns the row."
  [rule]
  (let [id (:rule/id rule)]
    (swap! rule-registry
           (fn [chain]
             (if (some #(= id (:rule/id %)) chain)
               (let [seen (volatile! false)]
                 (into []
                       (keep (fn [r]
                               (cond
                                 (not= id (:rule/id r)) r
                                 @seen                   nil
                                 :else                   (do (vreset! seen true) rule))))
                       chain))
               (conj chain rule)))))
  rule)

(defn preds "Snapshot of the pred-table." [] @pred-registry)
(defn binds "Snapshot of the bind-table." [] @bind-registry)
(defn rules "Snapshot of the ordered rule-chain." [] @rule-registry)

;; =============================================================================
;; Rule validation (loader teeth)
;; =============================================================================

(def ^:private rule-schema
  (delay (reg/schema :hive.formula/rule)))

(defn validate-rule
  "r/ok rule | r/err. Checks shape + that every `:when` pred is registered
   and the `:bind-fn` resolves. `:formula` id resolution is the formula
   registry's job, not checked here."
  [rule {:keys [pred-table bind-table]
         :or   {pred-table @pred-registry bind-table @bind-registry}}]
  (let [missing-pred (first (remove #(contains? pred-table %) (:when rule)))]
    (cond
      (not (m/validate @rule-schema rule))
      (r/err :formula/invalid-rule {:explain (m/explain @rule-schema rule)})

      missing-pred
      (r/err :formula/unknown-pred {:pred missing-pred :rule/id (:rule/id rule)})

      (not (contains? bind-table (:bind-fn rule)))
      (r/err :formula/unknown-bind-fn {:bind-fn (:bind-fn rule)
                                       :rule/id (:rule/id rule)})

      :else (r/ok rule))))

(m/=> validate-rule [:=> [:cat :map :map] result-of])

;; =============================================================================
;; Selection (pure under injection)
;; =============================================================================

(defn- rule-matches?
  "Every `:when` predicate of `rule` holds for `smell`. An unregistered pred
   fails closed (never matches)."
  [pt rule smell]
  (every? (fn [pk]
            (if-let [f (get pt pk)]
              (boolean (f smell))
              false))
          (:when rule)))

(defn select
  "Fold the rule-chain against `smell` -> :hive.formula/selection.

   A smell whose `:kind` has a REGISTERED variant is validated first and, on
   mismatch, refused as {:status :needs-review :reason :formula/invalid-smell}
   before any rule runs — fail closed. A kind with no registered variant is
   not validated, so a new detector is never blocked by the gate. Pass
   `:validate-smell? false` to skip it.

   First rule whose `:when` preds all hold wins. Its bind-fn produces the
   plan inputs; a rule confidence >= threshold AND a successful bind yields
   :auto-select, else :needs-review. No matching rule -> :no-match. An
   absent or erroring bind-fn -> :needs-review carrying :reason.

   Reads the registry atoms by default; inject {:pred-table :bind-table
   :rule-chain :variant-table :threshold :validate-smell?} for a pure call."
  ([smell] (select smell {}))
  ([smell {:keys [pred-table bind-table rule-chain variant-table threshold
                  validate-smell?]
           :or   {threshold default-threshold validate-smell? true}}]
   (let [pt (or pred-table @pred-registry)
         bt (or bind-table @bind-registry)
         rc (or rule-chain @rule-registry)
         vt (or variant-table @variant-registry)
         explain (when validate-smell? (validate-smell smell vt))]
     (cond
       explain
       {:status :needs-review
        :reason :formula/invalid-smell
        :kind   (:kind smell)
        :explain (str explain)}

       :else
       (let [rule (first (filter #(rule-matches? pt % smell) rc))]
         (if (nil? rule)
           {:status :no-match}
           (let [base {:rule/id    (:rule/id rule)
                       :formula    (:formula rule)
                       :confidence (:confidence rule)}
                 bf   (get bt (:bind-fn rule))]
             (if (nil? bf)
               (assoc base :status :needs-review :reason :formula/unknown-bind-fn)
               (let [bound (bf smell)]
                 (if (r/err? bound)
                   (assoc base :status :needs-review :reason (:error bound))
                   (let [{:keys [bindings facts mode]} (:ok bound)
                         status (if (>= (:confidence rule) threshold)
                                  :auto-select :needs-review)]
                     (assoc base :status status
                            :mode mode :bindings bindings :facts facts))))))))))))

(m/=> select
  [:function
   [:=> [:cat :map] :map]
   [:=> [:cat :map :map] :map]])
