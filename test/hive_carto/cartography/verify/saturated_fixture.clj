(ns hive-carto.cartography.verify.saturated-fixture
  "Rung-4 fixture: EVERY contract here pins arity and a return and nothing
   about its inputs, and the body violates that return for string input."
  (:require [malli.core :as m]))

(defn stub
  "Returns a string for string input, violating the declared :boolean return."
  [x]
  (if (string? x) "not-a-boolean" true))

(m/=> stub [:=> [:cat :any] :boolean])
