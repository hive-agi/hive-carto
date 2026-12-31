(ns hive-carto.artisan.carto.algebra.project
  (:require [hive-carto.artisan.carto.algebra.anchor :as anchor]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as s]))

(declare project-by-file group-by-file)

(defn project-by-file
  "Return a CartoPatch containing only ops whose anchor `:file` is in
   `file-set`. Ops with no derivable file (qn-only without explicit
   `:file`) are EXCLUDED — caller should resolve qns to files first if
   they want those.

   `file-set` may be a set or any seqable convertible to a set."
  [patch-in file-set]
  (let [files (set file-set)
        flat  (patch/flatten-patch patch-in)
        kept  (filterv (fn [op]
                         (when-let [f (:file (anchor/op-anchor op))]
                           (contains? files f)))
                       flat)]
    (apply patch/concat-patch kept)))

(defn group-by-file
  "Split `patch` into a `{file-or-::no-file → CartoPatch}` map. Ops with
   no derivable file fall into the `::no-file` bucket. Each bucket is
   built via `concat-patch` so it remains a valid CartoPatch."
  [patch-in]
  (let [flat (patch/flatten-patch patch-in)
        by   (group-by (fn [op]
                         (or (:file (anchor/op-anchor op)) ::no-file))
                       flat)]
    (into {}
          (map (fn [[k ops]] [k (apply patch/concat-patch ops)]))
          by)))

(m/=> project-by-file [:=> [:cat s/Patch [:or [:set :string] [:sequential :string]]] s/Patch])

(m/=> group-by-file [:=> [:cat s/Patch] [:map-of [:or :string :keyword] s/Patch]])
