(ns hive-carto.cartography.scan.render.collect
  "Pipeline layer: compose the render parser (boundary IO) with the pure edge
   resolver into the single :collect-render-fn closure scan's build-collectors
   folds in — mirroring the scan edge-collector shape (fn [name->id] -> [edge]).
   Render trees are parsed ONCE per scan; the closure only re-resolves on retry.
   Rationale: an earlier design decision."
  (:require [hive-carto.cartography.scan.render.parser :as parser]
            [hive-carto.cartography.scan.render.recognize :as recognize]))

(defn build-render-collector
  "Given `file-ns` {abs-path -> ns}, parse the render trees once and return a
   (fn [name->id] -> [CollectedRenderEdge]) collector. No-op ([]-yielding) for
   scopes with no hiccup-dialect files."
  [file-ns]
  (let [trees (parser/parse-render file-ns)]
    (fn [name->id] (recognize/collect-render-edges trees name->id))))
