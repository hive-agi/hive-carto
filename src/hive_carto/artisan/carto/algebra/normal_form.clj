(ns hive-carto.artisan.carto.algebra.normal-form
  (:require [hive-carto.artisan.carto.algebra.anchor :as anchor]
            [hive-carto.artisan.carto.algebra.cancellation :as cancellation]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as s]))

(declare canonicalize equiv?)

(defn canonicalize
  "Return a canonical form of `patch`: flatten, sort by anchor key,
   simplify, rebuild via `concat-patch`. Idempotent.

   Two patches that differ only by op order or by inverse-pair noise
   produce the SAME canonical value, so `(= (canonicalize a) (canonicalize b))`
   is a reliable equivalence test (and `equiv?` wraps that)."
  [patch-in]
  (let [flat   (patch/flatten-patch patch-in)
        sorted (vec (sort-by anchor/anchor-key flat))]
    (cancellation/simplify (apply patch/concat-patch sorted))))

(defn equiv?
  "True iff `a` and `b` flatten to the same op sequence after
   canonicalize. Stronger than `=` on raw patches because it ignores op
   order on disjoint resources and inverse-pair noise."
  [a b]
  (= (patch/flatten-patch (canonicalize a))
     (patch/flatten-patch (canonicalize b))))

(m/=> canonicalize [:=> [:cat s/Patch] s/Patch])

(m/=> equiv? [:=> [:cat s/Patch s/Patch] :boolean])
