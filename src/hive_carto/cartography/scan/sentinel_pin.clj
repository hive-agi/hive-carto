;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.sentinel-pin
  "L5 sentinel-pin boundary: idempotent :carto backend identity pin.

   Keeps the pure config-resolve + sentinel compare/throw control flow; the
   active-backend resolution effect is injected via ports/ISentinelStore."
  (:require [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.sentinel :as sentinel]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-dsl.result :as r]))

(defn pin-sentinel-if-needed!
  "Idempotent backend pin invoked after a successful carto upsert.
   Writes sentinel on first scan; no-op when already matching active backend.
   Throws ex-info on :carto/sentinel-config-failed, :carto/sentinel-write-failed,
   :carto/sentinel-corrupt, or :carto/backend-mismatch."
  [sentinel-backend]
  (let [cfg-r (carto-config/resolve-cartography-config)]
    (when (r/err? cfg-r)
      (throw (ex-info "carto: sentinel config resolution failed"
                      {:tag :carto/sentinel-config-failed :err cfg-r})))
    (let [{:keys [sentinel-path collection-name]} (:ok cfg-r)
          backend-kw (ports/-active-backend sentinel-backend)]
      (when backend-kw
        (let [s-r (sentinel/read! sentinel-path)]
          (cond
            (= :sentinel-missing (:error s-r))
            (let [w-r (sentinel/write! sentinel-path
                                       (sentinel/make-payload
                                        {:backend    backend-kw
                                         :collection collection-name}))]
              (when (r/err? w-r)
                (throw (ex-info "carto: sentinel write failed"
                                {:tag :carto/sentinel-write-failed :err w-r}))))

            (r/ok? s-r)
            (when (not= (:backend (:ok s-r)) backend-kw)
              (throw (ex-info "carto: sentinel backend mismatch"
                              {:tag              :carto/backend-mismatch
                               :sentinel-backend (:backend (:ok s-r))
                               :active-backend   backend-kw
                               :sentinel-path    sentinel-path})))

            :else
            (throw (ex-info "carto: sentinel read failed"
                            {:tag :carto/sentinel-corrupt :err s-r}))))))))