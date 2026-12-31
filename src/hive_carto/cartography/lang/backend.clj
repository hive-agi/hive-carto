;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.backend
  "Language BACKENDS: what a language tier can do, declared as data, and the
   ONE place that checks it before a verb dispatches.

   The port family already exists in `lang.ports`; this namespace names it by
   ROLE and does not add a parallel one:

     capability  port it is proven by      role
     :read?      ILangIndex                code graph source: nodes + edges
     :resolve?   ILangRefs                 symbol resolver: every site of a name
     :search?    ILangPattern              structural search: pattern -> holes
     :write?     ILangEdit                 form writer: the edit path

   A backend registers `{:id :name :capabilities {...} :ctor}`. Capabilities
   are DATA, so a backend can DECLARE LESS than its tier could do (a read-only
   mount of a writable tier), and `conformance-violations` holds the other
   direction: declaring a capability whose port the tier does not satisfy is
   a lie the conformance test catches.

   `refusal` is the single check. A verb asks `(refusal op entry)` and either
   gets nil or a Failure naming the backend and the missing capability; no
   verb reimplements the comparison, and nothing here names a language.

   Pure over the registry atom: no filesystem, no index, no require of a tier
   library, so an AOT compile of a consumer never drags one in."
  (:require [clojure.string :as str]
            [hive-carto.cartography.lang.ports :as ports]
            [malli.core :as m]))

;; =============================================================================
;; The vocabulary
;; =============================================================================

(def capability-ports
  "Capability -> the existing port that PROVES it. The role names the card
   asks for (code graph source, symbol resolver, structural search, form
   writer) are these protocols, named once here."
  {:read?    ports/ILangIndex
   :resolve? ports/ILangRefs
   :search?  ports/ILangPattern
   :write?   ports/ILangEdit})

(def capabilities-order
  "Every capability, in the order a declaration prints."
  [:read? :resolve? :search? :write?])

(def required-capability
  "Verb -> the capability it needs. Open by construction: a verb not listed
   needs nothing and is never refused here."
  {:detect            :read?
   :refs              :resolve?
   :structural-search :search?
   :write-form        :write?
   :insert-form       :write?
   :delete-form       :write?
   :refactor-tx       :write?
   :rename-symbol     :write?})

(def Capabilities
  "A capability declaration. Closed: an absent key reads as NOT declared."
  [:map {:closed true}
   [:read?    {:optional true} :boolean]
   [:resolve? {:optional true} :boolean]
   [:search?  {:optional true} :boolean]
   [:write?   {:optional true} :boolean]])

(def BackendEntry
  "What a backend registers."
  [:map
   [:id           :keyword]
   [:name         :string]
   [:capabilities Capabilities]
   [:ctor         ifn?]])

;; =============================================================================
;; Registry
;; =============================================================================

(defonce ^:private registry (atom {}))

(defn register!
  "Register (or replace) a backend under its `:id`. `:name` defaults to the
   id's name. Returns the stored entry; a malformed entry throws, because a
   capability declaration that is not data cannot be checked."
  [entry]
  (let [entry (cond-> entry
                (and (map? entry) (keyword? (:id entry)) (nil? (:name entry)))
                (assoc :name (name (:id entry))))]
    (when-not (m/validate BackendEntry entry)
      (throw (ex-info "invalid backend entry"
                      {:entry entry
                       :explain (m/explain BackendEntry entry)})))
    (swap! registry assoc (:id entry) entry)
    entry))

(defn unregister!
  "Remove the backend `id`. Returns nil."
  [id]
  (swap! registry dissoc id)
  nil)

(defn backends
  "Every registered backend entry, ordered by id."
  []
  (vec (sort-by :id (vals @registry))))

(defn backend
  "The registered entry for `id` (keyword or string), or nil."
  [id]
  (when (or (keyword? id) (and (string? id) (not (str/blank? id))))
    (get @registry (keyword (if (keyword? id)
                              (name id)
                              (str/replace id #"^:" ""))))))

;; =============================================================================
;; Declaration <-> tier
;; =============================================================================

(defn derived-capabilities
  "What `tier` can do, read off the ports it satisfies. The adapter from the
   code that already exists to the declaration: a tier needs no registration
   to be checked, it is checked as what it implements."
  [tier]
  (into {}
        (map (fn [[cap port]] [cap (boolean (satisfies? port tier))]))
        capability-ports))

(defn declared?
  "True when `entry` declares capability `cap`."
  [entry cap]
  (true? (get-in entry [:capabilities cap])))

(defn declared-language
  "The language `tier` declares, or nil when it does not satisfy
   `ILangDialect` (e.g. a polyglot analyzer). Never throws."
  [tier]
  (when (satisfies? ports/ILangDialect tier)
    (ports/language tier)))

(defn- non-tier-id
  "Identity keyword for a value that is not a lang tier: its class's simple
   name, else the qualified name (anonymous or lambda classes have no simple
   name)."
  [tier]
  (let [^Class cls (class tier)
        simple     (.getSimpleName cls)]
    (keyword (if (seq simple) simple (.getName cls)))))

(defn entry-for-tier
  "The backend entry governing `tier`: the REGISTERED one for its language
   when there is one (the host's declaration is the authority, and may declare
   less than the tier can do), else an entry derived from the ports the tier
   satisfies.

   Total: a value that is not a lang tier (e.g. a polyglot analyzer) gets a
   derived entry keyed by its class, with `:tier? false` and the capabilities
   its ports prove, so `refusal` answers `:capability-missing` instead of
   throwing."
  [tier]
  (if-let [lang (declared-language tier)]
    (or (get @registry lang)
        {:id           lang
         :name         (name lang)
         :capabilities (derived-capabilities tier)
         :derived?     true})
    {:id           (non-tier-id tier)
     :name         (str "not a lang tier (" (.getName ^Class (class tier)) ")")
     :capabilities (derived-capabilities tier)
     :derived?     true
     :tier?        false}))

(defn conformance-violations
  "Capabilities `entry` declares true that `tier` does not satisfy the port
   for, in vocabulary order. Empty when the declaration is honest. Declaring
   LESS than the tier can do is not a violation."
  [entry tier]
  (vec (filter (fn [cap]
                 (and (declared? entry cap)
                      (not (satisfies? (get capability-ports cap) tier))))
               capabilities-order)))

;; =============================================================================
;; The gate
;; =============================================================================

(defn refusal
  "The ONE capability check. nil when `entry` may run `op`; otherwise a
   Failure `{:error :reason :capability-missing :backend :capability}` whose
   prose names the backend, the verb, the missing capability and what the
   backend does declare. A verb with no entry in `required-capability` is
   never refused."
  [op entry]
  (when-let [cap (get required-capability op)]
    (when-not (declared? entry cap)
      {:error      (str (name op) " refused: backend " (pr-str (:id entry))
                        " (" (:name entry) ") does not declare capability "
                        (pr-str cap) "; it declares "
                        (pr-str (into {}
                                      (map (fn [c] [c (declared? entry c)]))
                                      capabilities-order)))
       :reason     :capability-missing
       :backend    (:id entry)
       :capability cap})))

(defn tier-refusal
  "`refusal` for the backend governing `tier`."
  [op tier]
  (refusal op (entry-for-tier tier)))
