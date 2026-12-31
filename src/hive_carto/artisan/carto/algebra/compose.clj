(ns hive-carto.artisan.carto.algebra.compose
  (:require [hive-dsl.result :as r]
            [hive-carto.artisan.carto.algebra.conflict :as conflict]
            [hive-carto.artisan.carto.algebra.normal-form :as normal-form]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as s]))

(declare merge-patches)

(defn merge-patches
  "Compose `a` and `b` via `concat-patch` IFF they don't conflict.

   On success → `(r/ok {:patch (canonicalize merged)})`.
   On any conflict → `(r/err :conflict {:conflicts cs})` where `cs` is
   the same vec `conflicts` returns.

   Different from raw `concat-patch`: this is the SAFE composition —
   conflicts surface as data instead of latent corruption when the
   composite is applied."
  [a b]
  (let [cs (conflict/conflicts a b)]
    (if (empty? cs)
      (r/ok {:patch (normal-form/canonicalize (patch/concat-patch a b))})
      (r/err :conflict {:conflicts cs}))))

(m/=> merge-patches [:=> [:cat s/Patch s/Patch] s/PatchResult])
