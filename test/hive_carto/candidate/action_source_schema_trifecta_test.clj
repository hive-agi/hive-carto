(ns hive-carto.candidate.action-source-schema-trifecta-test
  (:require [hive-carto.candidate.action-source :as action-source]
            [hive-schemas.test :as schemas-test]))

(schemas-test/deftrifecta-from-schema proposed-action-value
  clojure.core/identity
  {:in action-source/ProposedAction
   :out action-source/ProposedAction
   :rel =
   :mutation true
   :num-tests 60})
