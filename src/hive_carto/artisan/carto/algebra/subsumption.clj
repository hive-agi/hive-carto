(ns hive-carto.artisan.carto.algebra.subsumption
  (:require [clojure.set :as set]
            [hive-carto.artisan.carto.algebra.normal-form :as normal-form]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as s]))

(declare subsumes?)

(defn subsumes?
  "True iff every flat op in `(canonicalize b)` already appears in
   `(canonicalize a)`. Useful for checking that a patch's effect is
   contained in another, e.g. detecting redundant speculative branches."
  [a b]
  (set/subset? (set (patch/flatten-patch (normal-form/canonicalize b)))
               (set (patch/flatten-patch (normal-form/canonicalize a)))))

(m/=> subsumes? [:=> [:cat s/Patch s/Patch] :boolean])
