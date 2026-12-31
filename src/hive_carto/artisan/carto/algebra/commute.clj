(ns hive-carto.artisan.carto.algebra.commute
  (:require [clojure.set :as set]
            [hive-carto.artisan.carto.algebra.anchor :as anchor]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as s]))

(declare patch-resource-keys commute?)

(defn patch-resource-keys
  "Set of `[file qn ns]` triples touched by the atomic ops of `patch`.
   Drops `:patch/concat` and `:patch/empty` (anchor nil)."
  [patch-in]
  (->> (patch/flatten-patch patch-in)
       (map anchor/op-anchor)
       (filter some?)
       (map (fn [a] [(or (:file a) "")
                     (or (:qn a) "")
                     (or (:ns a) "")]))
       set))

(defn commute?
  "True iff `a` and `b` touch disjoint resources — same-resource ops are
   ordering-sensitive (later writes can shadow earlier writes), so
   disjoint resources is sufficient for safe reordering."
  [a b]
  (empty? (set/intersection (patch-resource-keys a)
                            (patch-resource-keys b))))

(m/=> patch-resource-keys [:=> [:cat s/Patch] [:set [:tuple :string :string :string]]])

(m/=> commute? [:=> [:cat s/Patch s/Patch] :boolean])
