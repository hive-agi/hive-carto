;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.cljel-addon
  "The cljel semantic-edge analyzer exposed as a hive-addon IAddon (addon-id
   \"hive.knowledge.cljel\"), mirroring scan.render.addon. Owns the active
   ICljelAnalysisSource seam the scan collectors consult; health surfaces
   whether the clojure-elisp analyzer bridge is on the classpath (the silent
   degraded-env case). Registration into a concrete addon registry is the
   composition root's job."
  (:require [hive-addon.protocol :as proto]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.reload-fallback :as fallback]))

(defonce ^:private active (atom nil))

(defn current-source
  "The active ICljelAnalysisSource scan consults (default = analyzer bridge).
   A stored source that no longer satisfies the current ICljelAnalysisSource
   (its protocol was reloaded after it was built) is dropped for the default.
   The drop warns once through the hive-spi log port, naming the dropped
   instance's class; only the caller whose compare-and-set! wins logs."
  []
  (let [s @active]
    (if (and s (satisfies? ports/ICljelAnalysisSource s))
      s
      (do (when (and s (compare-and-set! active s nil))
            (log/warn (fallback/drop-warning :cljel-source "ICljelAnalysisSource" s)))
          (adapters/->CljelAnalysisSource)))))

(defn set-source!
  "Swap the active cljel analysis source (the addon's config seam). Returns it."
  [source]
  (reset! active source))

(defn make-addon
  "Create the CljelAnalysis IAddon instance (addon-id \"hive.knowledge.cljel\")."
  []
  (let [state (atom {:initialized? false})]
    (reify proto/IAddon
      (addon-id [_] "hive.knowledge.cljel")
      (addon-type [_] :native)
      (capabilities [_] #{:cartography})
      (initialize! [_ _config]
        (if (:initialized? @state)
          {:success? true :already-initialized? true}
          (do (set-source! (adapters/->CljelAnalysisSource))
              (reset! state {:initialized? true})
              (log/info "CljelAnalysis addon initialized (hive.knowledge.cljel): analyzer bridge active")
              {:success? true :errors []})))
      (shutdown! [_]
        (reset! state {:initialized? false})
        nil)
      (tools [_] [])
      (excluded-tools [_] #{})
      (schema-extensions [_] {})
      (hooks [_] {})
      (health [_]
        {:status (if (:initialized? @state) :ok :down)
         :details {:analyzer-on-classpath? (adapters/analyzer-available?)
                   :source (boolean @active)}}))))

(defn addon-ctor
  "Manifest constructor (META-INF/hive-addons/hive-carto-cljel.edn):
   config -> IAddon. The host mounter owns registration and lifecycle."
  [_config]
  (make-addon))

(defonce ^:private instance (atom nil))

(defn get-addon-instance
  "The singleton CljelAnalysis addon instance (constructed on first call)."
  []
  (or @instance (reset! instance (make-addon))))

(defn install!
  "Ensure the addon instance exists; returns it. Registration into a concrete
   addon registry is the composition root's (hive-mcp) job."
  []
  (get-addon-instance))