;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.runtime.ports
  "Host-neutral runtime capability boundary for hive-carto.

   The addon receives this map through IAddon constructor/initialize config at
   :runtime/ports. Carto code depends only on these namespaced function ports;
   a host owns the concrete adapters. Missing optional capabilities degrade at
   their call sites, while malformed injected values are rejected by Malli."
  (:require [clojure.set :as set]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(defn invokable?
  "True for a value that is a CALLABLE COLLABORATOR, not invokable data.

   Admits a fn, a Var and a MultiFn. Rejects the data-IFns — keyword, map,
   set, symbol, vector — because those are invokable by accident of the
   language: `(:kw x)` is a lookup, so a keyword installed as a port would
   answer nil for every call instead of failing, which is the silent-degrade
   this predicate exists to prevent.

   `fn?` alone is too narrow for the same reason it is wrong everywhere
   injection happens: a Var is IFn but NOT fn?, and `#'handler` is the seam
   that keeps a reload visible to callers."
  [value]
  (or (fn? value)
      (var? value)
      (instance? clojure.lang.MultiFn value)))

(def HostPorts
  "Open Malli schema for host functions understood by hive-carto.
   Open by design: newer hosts may inject additional capabilities without
   breaking an older addon.

   :kg/query is the legacy [slot query] reader. The :kg/slot-* keys carry the
   slot store's OWN arities (query [slot q inputs], transact! [slot tx-data],
   pull-entity [slot pattern eid], store [slot]) and are what
   `cartography.slots` substitutes for the hive-mcp vars — different arity is
   a different capability, so they get different keys rather than overloading
   one. All optional: a host that installs none keeps the historical
   resolve-by-name behaviour.

   Every port is `invokable?`, not `fn?`. Injection is precisely where a Var
   or a MultiFn legitimately arrives, and a Var is IFn but not fn? — so `fn?`
   made `install!` REJECT a var-injected port outright as
   :carto/invalid-runtime-ports, which is a harder failure than the
   `available?` false-negative it also caused. Bare `ifn?` would be the
   opposite error: it admits keywords and maps, and a keyword port answers
   nil for every call instead of failing."
  [:map
   [:memory/store {:optional true} [:fn invokable?]]
   [:embedding/embed-batch {:optional true} [:fn invokable?]]
   ;; (fn [memory-type texts] -> vectors or nil): one provider call in the
   ;; CALLER's admission lane, for interactive work (a search query vector,
   ;; `cartography.query-embed`). embed-batch is the bulk :batch lane and must
   ;; never carry a query.
   [:embedding/embed-interactive {:optional true} [:fn invokable?]]
   [:embedding/provider {:optional true} [:fn invokable?]]
   [:embedding/configured? {:optional true} [:fn invokable?]]
   ;; (fn [memory-type] -> pos-int width or nil): the width the host's
   ;; embedder emits for memory-type. Read by `cartography.vector-health` to
   ;; detect a :carto collection left at another width. Optional: absent
   ;; makes that check UNCHECKED, never a pass.
   [:embedding/dimension {:optional true} [:fn invokable?]]
   [:kg/register-schema! {:optional true} [:fn invokable?]]
   [:kg/infer-scope {:optional true} [:fn invokable?]]
   [:kg/resolve-project-id {:optional true} [:fn invokable?]]
   [:kg/query {:optional true} [:fn invokable?]]
   [:kg/slot-query {:optional true} [:fn invokable?]]
   [:kg/slot-transact! {:optional true} [:fn invokable?]]
   [:kg/slot-pull-entity {:optional true} [:fn invokable?]]
   [:kg/slot-store {:optional true} [:fn invokable?]]
   [:extension/get {:optional true} [:fn invokable?]]
   [:extension/register! {:optional true} [:fn invokable?]]
   [:extension/contribute-commands! {:optional true} [:fn invokable?]]
   [:extension/retract-contributions! {:optional true} [:fn invokable?]]
   ;; (fn [] -> bool): true when this JVM is shared by every agent the host
   ;; serves, so carto must run code under analysis in a worker JVM instead
   ;; (`cartography.worker-jvm/serving-jvm?`).
   [:host/shared-jvm? {:optional true} [:fn invokable?]]])

(def required-port-keys
  "Capabilities supplied by a full hive host. The addon can initialize with a
   subset, but health is :degraded until this set is present."
  #{:memory/store
    :embedding/embed-batch
    :embedding/provider
    :embedding/configured?
    :kg/register-schema!
    :kg/infer-scope
    :kg/resolve-project-id
    :kg/query
    :extension/get
    :extension/register!
    :extension/contribute-commands!
    :extension/retract-contributions!})

(defonce ^:private installed-ports (atom {}))

(defn install!
  "Validate and atomically install a host port map. Returns a hive-dsl Result."
  [candidate]
  (let [candidate (or candidate {})]
    (if (m/validate HostPorts candidate)
      (do (reset! installed-ports candidate)
          (r/ok candidate))
      (r/err :carto/invalid-runtime-ports
             {:explanation (m/explain HostPorts candidate)}))))

(defn clear!
  "Remove every installed host capability."
  []
  (reset! installed-ports {})
  nil)

(defn snapshot
  "Return the immutable current port map (primarily for tests/diagnostics)."
  []
  @installed-ports)

(defn port
  "Resolve one injected function, or nil when the capability is absent."
  [k]
  (get @installed-ports k))

(defn available?
  "True when capability `k` is installed.

   `invokable?`, not `fn?`: a Var is IFn but NOT fn?, and injecting
   `#'some-handler` as a port is the seam that keeps a reload visible to
   callers. Under `fn?` an installed var-port answered ABSENT and every caller
   took the degraded branch — silently, since a missing capability degrades
   rather than throws."
  [k]
  (invokable? (port k)))

(defn invoke!
  "Invoke required capability `k`; throw an actionable ex-info when absent."
  [k & args]
  (if-let [f (port k)]
    (apply f args)
    (throw (ex-info (str "hive-carto runtime port unavailable: " k)
                    {:error :carto/runtime-port-unavailable
                     :port k
                     :configured (set (keys @installed-ports))}))))

(defn invoke-or
  "Invoke capability `k` when present, otherwise return `fallback`.
   Exceptions from an installed adapter are intentionally not swallowed."
  [k fallback & args]
  (if-let [f (port k)]
    (apply f args)
    fallback))

(defn status
  "Proof-friendly readiness projection for health and Doctor evidence."
  []
  (let [configured (set (keys @installed-ports))
        missing    (set/difference required-port-keys configured)]
    {:ready?     (empty? missing)
     :configured (vec (sort configured))
     :missing    (vec (sort missing))}))

(def PortKey
  "A capability key: a keyword, normally one `HostPorts` names."
  [:and {:gen/elements [:kg/query :kg/infer-scope :memory/store :nope/absent :host/shared-jvm?]}
   :keyword])

(def PortStatus
  "What `status` projects."
  [:map {:closed true}
   [:ready? :boolean]
   [:configured [:vector :keyword]]
   [:missing [:vector :keyword]]])

(def InstallResult
  "`install!`: the installed map, or :carto/invalid-runtime-ports with Malli's explanation."
  [:or
   [:map [:ok :map]]
   [:map [:error [:= :carto/invalid-runtime-ports]] [:explanation :map]]])

(m/=> invokable? [:=> [:cat :any] :boolean])
(m/=> install! [:=> [:cat [:maybe [:map-of {:gen/elements [{} {:kg/query (fn [& _] nil)} {:kg/query :kw}]} :keyword :any]]]
                InstallResult])
(m/=> clear! [:=> [:cat] :nil])
(m/=> snapshot [:=> [:cat] [:map-of :keyword :any]])
(m/=> port [:=> [:cat PortKey] :any])
(m/=> available? [:=> [:cat PortKey] :boolean])
(m/=> invoke! [:=> [:cat PortKey [:* :any]] :any])
(m/=> invoke-or [:=> [:cat PortKey :any [:* :any]] :any])
(m/=> status [:=> [:cat] PortStatus])

(defmacro with-ports
  "Install `port-map` for body and restore the prior map in finally."
  [port-map & body]
  `(let [before# (snapshot)]
     (try
       (install! ~port-map)
       ~@body
       (finally
         (install! before#)))))
