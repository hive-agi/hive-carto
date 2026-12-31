;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.backend-verify
  "Sentinel<->registry backend verification + the degraded-mode flag.

   The effectful lookups (protocol registry, event dispatch) arrive through
   an injected `resolve-fn` so the caller owns the late-binding seam."
  (:require [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.sentinel :as sentinel]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-spi.log.ports :as log]))

(defonce degraded-state
  ;; nil = healthy; map = divergence payload stamped by mark-degraded!.
  (atom nil))

(defn degraded?
  "Public read: nil when carto is healthy, map describing the divergence
   when verify-carto-startup! / verify-carto-backend! ran in non-strict
   mode and detected a sentinel<->registry split."
  []
  @degraded-state)

(defn clear-degraded-state!
  "Reset the degraded-mode flag. Intended for tests + post-repair flows."
  []
  (reset! degraded-state nil))

(defn mark-degraded!
  "Stamp degraded-state with the divergence payload + emit a WARN log."
  [m]
  (let [payload (assoc m :detected-at (System/currentTimeMillis))]
    (reset! degraded-state payload)
    (log/warn "carto: DEGRADED MODE -" (:reason m) payload)
    payload))

(defn verify-carto-backend!
  "Pre-flight: reconcile sentinel against active :carto registration.
   Returns :ok or throws structured ex-info — every code path explicit.
   `resolve-fn` is the injected symbol->fn resolver (nil on miss).
   project-id is non-nil; it rides on the throw payload + dispatched
   event for traceability.

   Registry + store-status resolve through hive-spi (committed dep) first and
   fall back to the hive-mcp.protocols.memory aliases; both name the same vars,
   so the SPI probe is what makes the check work off the host classpath.

   Non-strict mode (CARTO_STRICT=false) does NOT throw on sentinel<->registry
   divergence; instead it stamps `degraded-state` so callers + catchup can
   surface the split-brain explicitly."
  [resolve-fn project-id]
  (let [cfg-r       (carto-config/resolve-cartography-config)
        _           (when-not (r/ok? cfg-r)
                      (throw (ex-info "carto: config resolution failed"
                                      {:tag :carto/config-resolution-failed
                                       :project-id project-id :result cfg-r})))
        {:keys [sentinel-path strict-mode?]} (:ok cfg-r)
        sentinel-r  (sentinel/read! sentinel-path)
        registered  (let [f (or (resolve-fn 'hive-spi.memory.registry/registered-stores)
                                (resolve-fn 'hive-mcp.protocols.memory/registered-stores))]
                      (if f (f) {}))
        carto-store (get registered :carto)
        ;; Normalize store-status :backend (string|keyword) to keyword so
        ;; comparison against sentinel-be (keyword from EDN) is type-stable.
        ;; pin-sentinel-if-needed! does the symmetric normalization.
        active-be   (when carto-store
                      (when-let [ss (or (resolve-fn 'hive-spi.memory.ports/store-status)
                                        (resolve-fn 'hive-mcp.protocols.memory/store-status))]
                        (rescue nil
                          (let [be (:backend (ss carto-store))]
                            (cond
                              (keyword? be) be
                              (string?  be) (keyword be)
                              :else         nil)))))
        sentinel-be (when (r/ok? sentinel-r) (get-in sentinel-r [:ok :backend]))
        dispatch!   (fn [ev]
                      (when-let [d (resolve-fn 'hive.events/dispatch-sync)]
                        (rescue nil (d ev))))]
    (cond
      (and (r/err? sentinel-r) (= :sentinel-corrupt (:error sentinel-r)))
      (throw (ex-info "carto: sentinel corrupt"
                      {:tag :carto/sentinel-corrupt :project-id project-id
                       :path sentinel-path :reason (:reason sentinel-r)}))

      (and (r/err? sentinel-r) (= :sentinel-missing (:error sentinel-r)))
      (do (log/info "carto: sentinel missing — first-write-pending"
                    {:project-id project-id :path sentinel-path})
          (clear-degraded-state!)
          :ok)

      (and (r/ok? sentinel-r) active-be (not= sentinel-be active-be))
      (do (dispatch! [:carto/backend-mismatch
                      {:project-id project-id
                       :sentinel sentinel-be :active active-be}])
          (if strict-mode?
            (throw (ex-info "carto: backend mismatch"
                            {:tag :carto/backend-mismatch :project-id project-id
                             :sentinel sentinel-be :active active-be}))
            (mark-degraded! {:project-id project-id
                             :tag        :carto/backend-mismatch
                             :sentinel   sentinel-be :active active-be
                             :reason     "sentinel<->registry backend mismatch"})))

      (and (r/ok? sentinel-r) (nil? carto-store))
      (do (dispatch! [:carto/store-unavailable
                      {:project-id project-id
                       :sentinel-backend sentinel-be}])
          (if strict-mode?
            (throw (ex-info "carto: store unavailable"
                            {:tag :carto/store-unavailable :project-id project-id
                             :sentinel-backend sentinel-be}))
            (mark-degraded! {:project-id project-id
                             :tag        :carto/store-unavailable
                             :sentinel   sentinel-be :active nil
                             :reason     (str "sentinel pinned " sentinel-be
                                              " but no :carto store registered "
                                              "(addon not loaded?) - queries will diverge")})))

      :else
      (do (clear-degraded-state!) :ok))))

(defn verify-carto-startup!
  "Startup-time consistency check between persisted sentinel and live
   `:carto` registration. `resolve-fn` is the injected symbol->fn resolver.

   Returns:
     :ok                 when registry matches sentinel (or sentinel is missing)
     {:err :tag :data}   on detected divergence (does NOT throw - startup
                         pipeline must keep marching even when carto is
                         degraded; the degraded-state atom carries the
                         actionable signal)

   Side effects: stamps `degraded-state` on divergence (WARN log), dispatches
   the divergence event, clears `degraded-state` on healthy verify."
  ([resolve-fn] (verify-carto-startup! resolve-fn carto-config/default-project-id))
  ([resolve-fn project-id]
   (try
     (verify-carto-backend! resolve-fn project-id)
     :ok
     (catch clojure.lang.ExceptionInfo e
       (let [data (ex-data e)
             tag  (:tag data)]
         ;; Strict mode threw - startup must NOT crash on this; mirror the
         ;; same divergence into degraded-state so the rest of the system
         ;; sees the same split-brain signal as non-strict mode would.
         (mark-degraded! {:project-id project-id
                          :tag        tag
                          :sentinel   (or (:sentinel data) (:sentinel-backend data))
                          :active     (:active data)
                          :reason     (str "startup verify failed (strict): "
                                           (ex-message e))})
         {:err tag :data data})))))
