(ns hive-carto.artisan.carto.algebra.anchor
  (:require [clojure.string :as str]
            [hive-dsl.adt :refer [adt-case]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as s]))

(declare op-anchor anchor-key)

(defn op-anchor
  "Return the addressing key for a single atomic CartoPatch op. Two ops
   with the same anchor target the same logical resource (file + qn +
   ns), so anchors drive both `commute?` and `conflicts`.

   Returns nil for `:patch/concat` and `:patch/empty` -- those are not
   atomic ops and have no single anchor.

   Shape:
     {:variant :delete-form    :qn   ?  :file ?}
     {:variant :insert-form                 :file ?}
     {:variant :replace-form   :qn   ?  :file ?}
     {:variant :add-require    :ns   ?  :file ?}
     {:variant :remove-require :ns   ?  :file ?}
     {:variant :create-file               :file ?}
     {:variant :alias-def      :qn   ?  :file ? :name ?}
     {:variant :insert-declare            :file ? :name ?}"
  [op]
  (adt-case patch/CartoPatch op
    :patch/delete-form    {:variant :delete-form
                           :qn      (patch/op-qn op)
                           :file    (patch/op-file op)}
    :patch/insert-form    {:variant :insert-form
                           :file    (patch/op-file op)}
    :patch/replace-form   {:variant :replace-form
                           :qn      (patch/op-qn op)
                           :file    (patch/op-file op)}
    :patch/add-require    {:variant :add-require
                           :file    (:file op)
                           :ns      (:ns op)}
    :patch/remove-require {:variant :remove-require
                           :file    (:file op)
                           :ns      (:ns op)}
    :patch/remove-import  {:variant :remove-import
                           :file    (:file op)
                           :class   (:class op)}
    :patch/create-file    {:variant :create-file
                           :file    (:file op)}
    :patch/alias-def      {:variant :alias-def
                           :file    (:file op)
                           :name    (:name op)
                           :qn      (:target-qn op)}
    :patch/insert-declare {:variant :insert-declare
                           :file    (:file op)
                           :name    (str/join "," (:names op))}
    :patch/edn-assoc-in   {:variant :edn-assoc-in
                           :file (:file op) :key-path (:key-path op)}
    :patch/edn-dissoc-in  {:variant :edn-dissoc-in
                           :file (:file op) :key-path (:key-path op)}
    :patch/concat         nil
    :patch/empty          nil))

(defn anchor-key
  "Canonical sort key derived from an op's anchor. Stable string tuple
   so vec-sort is deterministic across JVMs / locales."
  [op]
  (let [a (op-anchor op)]
    [(or (:file a) "")
     (or (:qn a) "")
     (or (:ns a) "")
     (str (:variant a))]))

(m/=> op-anchor [:=> [:cat s/Patch] [:maybe s/Anchor]])

(m/=> anchor-key [:=> [:cat s/Patch] [:tuple :string :string :string :string]])
