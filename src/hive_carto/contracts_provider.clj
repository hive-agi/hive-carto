;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.contracts-provider
  "Boundary — reifies the hive-contracts :IStructural port over hive-shape.

   The only hive-carto namespace that names a concrete structural
   implementation; every consumer calls hive-contracts.registry instead.

   register-providers! is idempotent and yields to an already-installed
   provider, so a host that registers its own :IStructural keeps it."
  (:require [hive-contracts.ports :as p]
            [hive-contracts.registry :as r]
            [hive-shape.core :as shape]
            [hive-shape.fs.ops :as shape-fs]
            [hive-shape.parse.forms :as shape-forms]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

(defn- carto-project-dir
  "Carto's own scope -> project-dir resolution, late-bound.

   `cartography.config` sits far above this boundary and pulls the store
   config with it, so it is resolved at call time rather than required — the
   provider stays loadable in a bare JVM. nil when that layer is unavailable."
  [scope]
  (when scope
    (try
      (when-let [f (requiring-resolve 'hive-carto.cartography.config/scope->project-dir)]
        (f scope))
      (catch Throwable _ nil))))

(defrecord ShapeStructural []
  p/IStructural
  (outline [_ params]
    (shape/outline params))
  (ns-declaration [_ params]
    (shape/ns-declaration params))
  (extract-form [_ params]
    (shape/extract-form params))
  (file-outline [_ source]
    (shape-forms/file-outline source))
  (discover-source-roots [_ project-dir]
    (shape-fs/discover-source-roots project-dir))
  ;; Resolution order matters: hive-shape can only concatenate
  ;; <hive-root>/<scope>, which is wrong for any checkout outside that root.
  ;; Carto's resolver answers from the index and the project tree first.
  (guess-project-dir [_ scope]
    (or (carto-project-dir scope)
        (shape-fs/guess-project-dir scope)))
  (parse-qn [_ qn]
    (shape-fs/parse-qn qn))
  (resolve-ns-to-file [_ ns-part project-dir]
    (shape-fs/resolve-ns-to-file ns-part project-dir))
  (resolve-ns-to-file [_ ns-part project-dir roots]
    (shape-fs/resolve-ns-to-file ns-part project-dir roots)))

(defn register-providers!
  "Install ShapeStructural as the :IStructural provider unless one is already
   registered. Idempotent. Returns #{:IStructural} when it installed one, #{}
   when an existing provider was left in place."
  []
  (if (r/registered? :IStructural)
    #{}
    (do (r/register! :IStructural (->ShapeStructural))
        (log/info "hive-carto.contracts-provider: registered :IStructural over hive-shape")
        #{:IStructural})))

(m/=> register-providers! [:=> :cat [:set [:= :IStructural]]])
