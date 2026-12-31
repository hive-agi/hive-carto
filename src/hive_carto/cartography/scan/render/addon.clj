(ns hive-carto.cartography.scan.render.addon
  "The hiccup render parser exposed as a hive-addon IAddon (addon-id
   \"hive.knowledge.render\"), mirroring hive-knowledge.role-addon. Gives the
   parser first-class ecosystem lifecycle (register/init/health/capabilities)
   through the shared hive-addon.protocol only — no coupling to any concrete
   registry (the composition root registers it). Rationale: an earlier design decision."
  (:require [hive-addon.protocol :as proto]
            [hive-carto.cartography.scan.render.dialect :as dialect]
            [hive-carto.cartography.scan.render.parser :as parser]
            [hive-carto.cartography.scan.render.protocol :as p]
            [hive-spi.log.ports :as log]))

(defn make-addon
  "Create the RenderParser IAddon instance (addon-id \"hive.knowledge.render\")."
  []
  (let [state (atom {:initialized? false})]
    (reify proto/IAddon
      (addon-id [_] "hive.knowledge.render")
      (addon-type [_] :native)
      (capabilities [_] #{:cartography})
      (initialize! [_ _config]
        (if (:initialized? @state)
          {:success? true :already-initialized? true}
          (do (parser/set-parser! parser/default-parser)
              (reset! state {:initialized? true})
              (log/info "RenderParser addon initialized (hive.knowledge.render): hiccup :renders parser active")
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
         :details {:dialects (mapv (comp name p/dialect-key) dialect/default-dialects)
                   :parser  (boolean (parser/current-parser))}}))))

(defn addon-ctor
  "Manifest constructor (META-INF/hive-addons/hive-carto-render.edn):
   config -> IAddon. The host mounter owns registration and lifecycle."
  [_config]
  (make-addon))

(defonce ^:private instance (atom nil))

(defn get-addon-instance
  "The singleton RenderParser addon instance (constructed on first call)."
  []
  (or @instance (reset! instance (make-addon))))

(defn install!
  "Ensure the addon instance exists; returns it. Registration into a concrete
   addon registry is the composition root's (hive-mcp) job."
  []
  (get-addon-instance))
