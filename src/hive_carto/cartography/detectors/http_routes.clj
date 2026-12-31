;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.http-routes
  "Expose mounted HTTP mutations and source provenance as Carto findings."
  (:require [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.pedestal-routes :as pedestal]))

(defn- finding [kind qn reason {:keys [file line sha256 table]}]
  (cond-> {:kind kind :qn (str qn) :file file :line (or line 1)
           :reason reason :confidence 1.0 :sha256 sha256}
    table (assoc :table (str table))))

(defn- mounted-routes [{:keys [checkout-root paths qn]}]
  (when-not checkout-root
    (throw (ex-info "Expected a resolved checkout scope for route sources" {})))
  (let [mount (when (string? qn) (symbol qn))]
    (when-not (qualified-symbol? mount)
      (throw (ex-info "Expected qn of a qualified Pedestal mount" {})))
    (let [{:keys [routes unresolved sources]} (pedestal/mutations-in-files checkout-root paths mount)]
      (into [] cat
            [(for [{:keys [method path handler route-name source]} routes]
               (assoc (finding :route handler "Mounted Pedestal mutation" source)
                      :method method :path path :handler (str handler)
                      :route-name (when (some? route-name) (str route-name))))
             (for [{:keys [table reason method path] :as source} unresolved]
               (assoc (finding :unresolved (or table mount) "Unresolved Pedestal route evidence" source)
                      :diagnostic reason :method method :path path))
             (for [source sources]
               (finding :source mount "Route source snapshot" source))]))))

(core/register! :action-coverage/http-routes
                {:description "Read mounted Pedestal mutations and exact source digests from a checkout."
                 :input-source :checkout
                 :footprint {:params-keys #{:checkout-root :paths :qn}}
                 :run-fn #'mounted-routes})
