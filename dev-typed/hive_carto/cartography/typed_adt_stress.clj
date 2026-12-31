(ns ^:typed.clojure hive-carto.cartography.typed-adt-stress
  "Typed Clojure stress fixture over hive-dsl macro-heavy surface:
   defadt (constructor/predicate/coercion defns + defonce registry),
   adt-case (case expansion), rescue (try/catch expansion)."
  (:require [typed.clojure :as t]
            [hive-dsl.adt :refer [defadt adt-case type-variants]]
            [hive-dsl.result :refer [rescue]]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defadt StressShape
  "Mixed data-carrying + enum variants."
  [:shape/circle {:radius number?}]
  [:shape/rect   {:w number? :h number?}]
  :shape/point)

(defadt StressMode
  "Pure enum ADT."
  :mode/fast
  :mode/slow)

(t/ann area [(t/Map t/Any t/Any) :-> t/Num])
(defn area [shape]
  (adt-case StressShape shape
    :shape/circle (* 3.14 (:radius shape) (:radius shape))
    :shape/rect   (* (:w shape) (:h shape))
    :shape/point  0))

(t/ann safe-area [t/Any :-> (t/U nil t/Num)])
(defn safe-area [x]
  (rescue nil (area x)))

(t/ann variants-of [:-> t/Any])
(defn variants-of [] (type-variants :adt/stress-shape))
