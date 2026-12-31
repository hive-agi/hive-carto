(ns hive-carto.cartography.verify.honest-fixture
  "The honest spelling of `saturated-fixture`: same body, same violation, but
   the argument position is pinned so a generator can reach it."
  (:require [malli.core :as m]))

(defn honest
  "Returns a string for string input, violating the declared :boolean return."
  [x]
  (if (string? x) "not-a-boolean" true))

(m/=> honest [:=> [:cat :string] :boolean])
