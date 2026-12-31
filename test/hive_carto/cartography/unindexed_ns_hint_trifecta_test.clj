(ns hive-carto.cartography.unindexed-ns-hint-trifecta-test
  "`carto ns` on an unindexed namespace names the scope and the current
   indexing command, `carto auto --scope <scope>`."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.query]
            [hive-test.trifecta :refer [deftrifecta]]))

(deftrifecta unindexed-ns-markdown-contract
  hive-carto.cartography.query/unindexed-ns-markdown
  {:golden-path "test/golden/hive-carto/unindexed-ns-markdown.edn"
   :cases       {:project-id ["demo.core" "hive-carto"]
                 :abs-path   ["demo.core" "/srv/projects/demo"]}
   :apply?      true
   :gen         (gen/tuple gen/string-alphanumeric gen/string-alphanumeric)
   :pred        #(and (str/includes? % "carto auto --scope")
                      (not (str/includes? % "codebase-map")))
   :mutations   [["stale-scan-hint"
                  (fn [ns-name _]
                    (str "No cartography data for `" ns-name
                         "`. Run `codebase-map scan` first."))]
                 ["scope-dropped"
                  (fn [ns-name _]
                    (str "No cartography data for `" ns-name "`. "
                         "Index it with `carto auto --scope <repo>`, then query again."))]]})
