(ns hive-carto.artisan.carto.algebra.conflict
  (:require [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as s]))

(declare conflict-replace-replace conflict-delete-then-mutate conflict-replace-after-delete conflict-delete-after-replace conflict-require-oscillation conflict-create-file-collision conflict-detectors conflicts)

(defn conflict-replace-replace
  [a-op b-op]
  (let [a-qn (patch/op-qn a-op)
        b-qn (patch/op-qn b-op)]
    (when (and (= :patch/replace-form (:adt/variant a-op))
               (= :patch/replace-form (:adt/variant b-op))
               (= a-qn b-qn)
               (not= (:new-body a-op) (:new-body b-op)))
      {:type   :replace-replace
       :a-op   a-op
       :b-op   b-op
       :detail (str "Both patches replace " a-qn
                    " with different bodies")
       :anchor {:qn a-qn}})))

(defn conflict-delete-then-mutate
  [a-op b-op]
  (let [a-qn (patch/op-qn a-op)
        b-qn (patch/op-qn b-op)]
    (when (and (= :patch/delete-form (:adt/variant a-op))
               (= :patch/replace-form (:adt/variant b-op))
               (= a-qn b-qn))
      {:type   :delete-then-mutate
       :a-op   a-op
       :b-op   b-op
       :detail (str "Patch a deletes " a-qn
                    " but patch b mutates the same form")
       :anchor {:qn a-qn}})))

(defn conflict-replace-after-delete
  [a-op b-op]
  (let [a-qn (patch/op-qn a-op)
        b-qn (patch/op-qn b-op)]
    (when (and (= :patch/replace-form (:adt/variant a-op))
               (= :patch/delete-form (:adt/variant b-op))
               (= a-qn b-qn))
      {:type   :replace-after-delete
       :a-op   a-op
       :b-op   b-op
       :detail (str "Patch a replaces " a-qn
                    " but patch b deletes the same form")
       :anchor {:qn a-qn}})))

(defn conflict-delete-after-replace
  [a-op b-op]
  ;; symmetric duplicate of :delete-then-mutate so callers get both
  ;; type tags surfaced. Same anchor; emitted alongside.
  (let [a-qn (patch/op-qn a-op)
        b-qn (patch/op-qn b-op)]
    (when (and (= :patch/delete-form (:adt/variant a-op))
               (= :patch/replace-form (:adt/variant b-op))
               (= a-qn b-qn))
      {:type   :delete-after-replace
       :a-op   a-op
       :b-op   b-op
       :detail (str "Symmetric tag: delete + replace on " a-qn)
       :anchor {:qn a-qn}})))

(defn conflict-require-oscillation
  [a-op b-op]
  (let [av (:adt/variant a-op)
        bv (:adt/variant b-op)]
    (when (and (or (and (= av :patch/add-require)
                        (= bv :patch/remove-require))
                   (and (= av :patch/remove-require)
                        (= bv :patch/add-require)))
               (= (:file a-op) (:file b-op))
               (= (:ns a-op) (:ns b-op)))
      {:type   :require-oscillation
       :a-op   a-op
       :b-op   b-op
       :detail (str "Patches add+remove require " (:ns a-op)
                    " on " (:file a-op))
       :anchor {:file (:file a-op) :ns (:ns a-op)}})))

(defn conflict-create-file-collision
  [a-op b-op]
  (when (and (= :patch/create-file (:adt/variant a-op))
             (= :patch/create-file (:adt/variant b-op))
             (= (:file a-op) (:file b-op))
             (not= (:ns-form a-op) (:ns-form b-op)))
    {:type   :create-file-collision
     :a-op   a-op
     :b-op   b-op
     :detail (str "Both patches create " (:file a-op)
                  " with different ns-form")
     :anchor {:file (:file a-op)}}))

(def ^:private conflict-detectors
  [conflict-replace-replace
   conflict-delete-then-mutate
   conflict-replace-after-delete
   conflict-delete-after-replace
   conflict-require-oscillation
   conflict-create-file-collision])

(defn conflicts
  "Detect cross-patch conflicts. Walk the cartesian product of
   `(flatten-patch a) × (flatten-patch b)` and emit one record per
   detector hit.

   Conflict shape:
     {:type    :replace-replace        ;; or one of the kw tags below
              | :delete-then-mutate
              | :replace-after-delete
              | :delete-after-replace
              | :require-oscillation
              | :create-file-collision
      :a-op   <CartoPatch op from a>
      :b-op   <CartoPatch op from b>
      :detail \"human-readable summary\"
      :anchor {…}}

   Within-patch self-conflicts are NOT checked — callers compose
   intentionally; only cross-patch conflicts surface here. Returns an
   EMPTY vec when none fire."
  [a b]
  (let [as (patch/flatten-patch a)
        bs (patch/flatten-patch b)]
    (vec
     (for [a-op as
           b-op bs
           detector conflict-detectors
           :let [hit (detector a-op b-op)]
           :when hit]
       hit))))

(m/=> conflict-replace-replace [:=> [:cat s/Patch s/Patch] [:maybe s/Conflict]])

(m/=> conflict-delete-then-mutate [:=> [:cat s/Patch s/Patch] [:maybe s/Conflict]])

(m/=> conflict-replace-after-delete [:=> [:cat s/Patch s/Patch] [:maybe s/Conflict]])

(m/=> conflict-delete-after-replace [:=> [:cat s/Patch s/Patch] [:maybe s/Conflict]])

(m/=> conflict-require-oscillation [:=> [:cat s/Patch s/Patch] [:maybe s/Conflict]])

(m/=> conflict-create-file-collision [:=> [:cat s/Patch s/Patch] [:maybe s/Conflict]])

(m/=> conflicts [:=> [:cat s/Patch s/Patch] [:vector s/Conflict]])
