(ns hive-carto.artisan.carto.algebra.invert
  (:require [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as s]))

(declare invert-children invert-syntactic)

(defn invert-children
  "Invert each child patch, REVERSE order, fold into a single result.
   Errors collect their `:ops` payload so the caller sees every op the
   inverse can't handle."
  [patches]
  (let [results (mapv invert-syntactic patches)
        errs    (filterv r/err? results)]
    (if (seq errs)
      (r/err :needs-old-state
             {:ops (vec (mapcat :ops errs))})
      (r/ok {:patch (apply patch/concat-patch
                           (reverse (mapv #(:patch (:ok %)) results)))}))))

(defn invert-syntactic
  "Algebraic syntactic inverse of `patch`. Returns r/ok / r/err.

   Well-defined cases (returns r/ok with `:patch`):
     - `:patch/empty`           → empty-patch
     - `:patch/concat`          → recursively invert children, reverse
                                   order, concat
     - `:patch/add-require`     → `:patch/remove-require` same {:file :ns}
                                   (drops `:as` — re-add must specify it)
     - `:patch/remove-require`  → `:patch/add-require` with `:as nil`
                                   (we don't track the original alias)

   All other ops need pre-state to invert (we'd need the original body
   for replace, the form text for delete, the post-anchor for insert,
   …). Those return r/err `:needs-old-state` with the unsupported ops
   under `:ops`. A future state-aware `invert-with-state` will plug in
   here.

   Err shape: `{:error :needs-old-state :ops [op …]}`."
  [patch-in]
  (adt-case patch/CartoPatch patch-in
    :patch/empty
    (r/ok {:patch patch/empty-patch})

    :patch/concat
    (invert-children (:patches patch-in))

    :patch/add-require
    (r/ok {:patch (patch/carto-patch
                   :patch/remove-require
                   {:file (:file patch-in) :ns (:ns patch-in)})})

    :patch/remove-require
    (r/ok {:patch (patch/carto-patch
                   :patch/add-require
                   {:file (:file patch-in) :ns (:ns patch-in) :as nil})})

    ;; Restoring an import needs the (:import [pkg Class]) grouping and the
    ;; position it was removed from, neither of which the op carries.
    :patch/remove-import
    (r/err :needs-old-state {:ops [patch-in]})

    :patch/delete-form
    (r/err :needs-old-state {:ops [patch-in]})

    :patch/insert-form
    (r/err :needs-old-state {:ops [patch-in]})

    :patch/replace-form
    (r/err :needs-old-state {:ops [patch-in]})

    :patch/create-file
    (r/err :needs-old-state {:ops [patch-in]})

    :patch/alias-def
    (r/err :needs-old-state {:ops [patch-in]})

    :patch/edn-assoc-in
    (r/err :needs-old-state {:ops [patch-in]})

    :patch/edn-dissoc-in
    (r/err :needs-old-state {:ops [patch-in]})

    :patch/insert-declare
    (r/err :needs-old-state {:ops [patch-in]})))

(m/=> invert-children [:=> [:cat [:sequential s/Patch]] s/PatchResult])

(m/=> invert-syntactic [:=> [:cat s/Patch] s/PatchResult])
