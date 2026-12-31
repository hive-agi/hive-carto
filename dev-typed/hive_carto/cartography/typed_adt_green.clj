(ns ^:typed.clojure hive-carto.cartography.typed-adt-green
  "GREEN exemplar: the annotation seam that makes defadt code type-check.
   t/ann on the library var + per-variant HMap union aliases."
  (:require [typed.clojure :as t]
            [hive-dsl.adt :refer [defadt adt-case]]
            [hive-dsl.result :refer [rescue]]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(t/ann hive-dsl.adt/register-type! [t/Kw (t/Map t/Any t/Any) :-> t/Any])

(defadt GreenShape
  [:shape/circle {:radius number?}]
  [:shape/rect   {:w number? :h number?}]
  :shape/point)

;; defadt expands to a type-descriptor var the checker sees as unannotated, and
;; adt-case references it once per branch — 6 references, 6 errors without this.
;; ^:no-check because the descriptor is DATA the macro built, not code to check.
;;
;; :variants is typed CONCRETELY, not left inside a (t/Map t/Any t/Any). The
;; expansion calls (contains? (:variants GreenShape) k) three times — once in
;; each constructor arity and once in ->green-shape. Under a bare Map the
;; lookup yields t/Any, which is not Associative, and all three applications
;; fail. Naming the field a Set of keywords is the whole seam.
(t/ann ^:no-check GreenShape
       (t/HMap :mandatory {:variants (t/Set t/Kw)}
               :complete? false))

(t/defalias CircleV (t/HMap :mandatory {:adt/variant ':shape/circle :radius t/Num}))
(t/defalias RectV   (t/HMap :mandatory {:adt/variant ':shape/rect :w t/Num :h t/Num}))
(t/defalias PointV  (t/HMap :mandatory {:adt/variant ':shape/point}))
(t/defalias ShapeV  (t/U CircleV RectV PointV))

(t/ann area [ShapeV :-> t/Num])
(defn area [shape]
  (adt-case GreenShape shape
    :shape/circle (* 3.14 (:radius shape) (:radius shape))
    :shape/rect   (* (:w shape) (:h shape))
    :shape/point  0))

(t/ann safe-area [ShapeV :-> (t/U nil t/Num)])
(defn safe-area [x]
  (rescue nil (area x)))
