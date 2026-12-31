;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.interceptors.registry
  "Registration and state for carto-editing interceptors.

   Owns the process-wide TTL caches and single-permit gates that back the
   read-path snippet lookup + hash-store fetch, plus the post-init hook that
   installs the four carto interceptors on :file/read and :file/write event
   chains.

   Separated from interceptors.clj so the chain-factory and error-assembly
   modules stay focused on their own concerns (SLAP split: registry | chain
   | errors)."
  (:require [hive-carto.carto-editing.bridges :as bridges]
            [hive-weave.gate :as gate]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

;; =============================================================================
;; TTL Caches
;; =============================================================================

(def snippet-cache
  "{[file-path project-id] -> {:at long :snippets [entries]}} TTL cache.
   Populated by find-carto-snippets-for-file, invalidated by
   invalidate-snippet-cache! on :file/write. Global because it's read across
   interceptor phases and events."
  (atom {}))

(def hash-store-cache
  "{project-id -> {:at long :hashes {file-path hash}}} TTL cache for the
   carto hash store. The store is a single memory entry tagged [carto hashes]
   — fetching it on every :file/read is wasteful, so we memoize with the same
   TTL as the snippet cache."
  (atom {}))

(def snippet-warming
  "Set of [file-path project-id] keys with a pre-warm future in flight. Guards
   against duplicate background queries (diagnostic only — actual serialization
   is enforced by `snippet-query-gate` below)."
  (atom #{}))

;; =============================================================================
;; Gates
;; =============================================================================

(def snippet-query-gate
  "Process-wide single-permit gate serializing cold Milvus tag-filter queries
   for carto snippet lookups. Concurrent :file/read dispatches that miss the
   cache queue here; holders re-check the cache after acquiring the permit so
   duplicate Milvus fetches never fire."
  (gate/gate {:permits    1
              :timeout-ms 30000
              :name       "carto/snippet-query"}))

(def hash-store-gate
  "Process-wide single-permit gate serializing cold carto hash-store fetches.
   Same re-check-on-acquire pattern as `snippet-query-gate`."
  (gate/gate {:permits    1
              :timeout-ms 30000
              :name       "carto/hash-store"}))

;; =============================================================================
;; Event-chain registration
;; =============================================================================

(defn register!
  "Append the carto interceptors to their respective event chains.

   Reload-safe: hive.events/append-interceptor! is idempotent by :id
   and skips existing entries, which would leave stale closures in the chain
   after an nREPL reload. To guarantee the chain reflects the current code,
   this first unregisters :file/read and :file/write via unreg-event and then
   re-runs events/register-events! to rebind the handlers, before appending
   the interceptors.

   Called as a post-init hook from hive-knowledge.init.

   Read-path (:file/read):
   - carto-freshness (:before) + carto-enrich (:after)

   Write-path (:file/write):
   - carto-resolve (:before) + carto-propagate (:after)
     + carto-tidy-on-write (:after, opt-in via services.carto.tidy-on-write?)"
  [freshness enrich resolve propagate tidy]
  (let [append!     (requiring-resolve 'hive.events/append-interceptor!)
        unreg!      (requiring-resolve 'hive.events/unreg-event)
        reg-events! (requiring-resolve 'hive-carto.carto-editing.events/register-events!)]
    ;; Drop stale closures — unreg removes the event handler + its chain.
    (when unreg!
      (unreg! :file/read)
      (unreg! :file/write))
    ;; Rebind handlers with empty chains.
    (when reg-events!
      (reg-events!))
    ;; Fresh interceptors — compiled from the current ns, not cached.
    (append! :file/read freshness)
    (append! :file/read enrich)
    (append! :file/write resolve)
    (append! :file/write propagate)
    (append! :file/write tidy)
    (log/info "carto-interceptors: registered carto-freshness + carto-enrich on :file/read")
    (log/info "carto-interceptors: registered carto-resolve + carto-propagate + carto-tidy-on-write on :file/write")))

(def Interceptor
  "A hive.events interceptor map: an `:id` plus its phase fns."
  [:map [:id :keyword]])

(m/=> register! [:=> [:cat Interceptor Interceptor Interceptor Interceptor Interceptor] :nil])

(defn registration-gap
  "The part of the carto :file/write wiring that is missing, or nil when it
   is complete. Pure over its ports.

   `registered?`  (fn [event-id] -> bool), the event core's handler check.
   `interceptors` (fn [event-id] -> [interceptor]), the event's chain.

   -> :handler       no :file/write handler is registered
      :interceptors  a handler is registered but :carto-resolve is not on
                     its chain
      nil            both are present"
  [{:keys [registered? interceptors]}]
  (cond
    (not (registered? :file/write)) :handler
    (not-any? #(= :carto-resolve (:id %)) (interceptors :file/write)) :interceptors
    :else nil))

(def RegistrationPorts
  "The event core's handler check and chain lookup."
  [:map
   [:registered? ifn?]
   [:interceptors ifn?]])

(m/=> registration-gap
  [:=> [:cat RegistrationPorts] [:maybe [:enum :handler :interceptors]]])

(defn applied?
  "Check which carto-editing interceptors are registered. For verification."
  []
  (let [get-interceptors (bridges/try-resolve 'hive.events/get-interceptors)]
    (if get-interceptors
      {:file-read-carto-freshness?   (boolean (some #(= :carto-freshness (:id %))
                                                    (get-interceptors :file/read)))
       :file-read-carto-enrich?      (boolean (some #(= :carto-enrich (:id %))
                                                    (get-interceptors :file/read)))
       :file-write-carto-resolve?    (boolean (some #(= :carto-resolve (:id %))
                                                    (get-interceptors :file/write)))
       :file-write-carto-propagate?  (boolean (some #(= :carto-propagate (:id %))
                                                    (get-interceptors :file/write)))
       :file-write-carto-tidy-on-write? (boolean (some #(= :carto-tidy-on-write (:id %))
                                                       (get-interceptors :file/write)))}
      {:error "events.core not available"})))

(m/=> applied?
  [:=> [:cat]
   [:or
    [:map
     [:file-read-carto-freshness? :boolean]
     [:file-read-carto-enrich? :boolean]
     [:file-write-carto-resolve? :boolean]
     [:file-write-carto-propagate? :boolean]
     [:file-write-carto-tidy-on-write? :boolean]]
    [:map [:error :string]]]])
