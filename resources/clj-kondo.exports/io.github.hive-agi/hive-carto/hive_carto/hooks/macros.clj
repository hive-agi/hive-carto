(ns hive-carto.hooks.macros
  "clj-kondo hooks for Carto macros that generate vars."
  (:require [clj-kondo.hooks-api :as api]))

(defn defrecipe
  "Model defrecipe as the generated recipe-<name> function."
  [{:keys [node]}]
  (let [[_ name-node doc-node _meta-node params-node & body] (:children node)
        recipe-name (symbol (str "recipe-" (name (api/sexpr name-node))))
        generated   (with-meta (api/token-node recipe-name) (meta name-node))]
    {:node (api/list-node
            (list* (api/token-node 'defn)
                   generated
                   doc-node
                   params-node
                   body))}))
