;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.kernel.patch
  "CartoPatch ADT — immutable composable code refactoring operations.

   Patches are DATA, not effects. They describe intent and can be
   inspected, serialized, previewed, and validated before applying.

   Composition via `concat-patch` forms a monoid with `empty-patch` as identity.

   Kernel of the artisan.carto bounded context (relocated from the legacy
   `hive-carto.carto-editing.patch` in ARTISAN-T6-V2). The legacy name
   is retained as a re-export shim until removal milestone 2026-08-28."
  (:require [hive-dsl.adt :refer [defadt adt-case]]
            [clojure.string :as str]
            [hive-carto.artisan.carto.kernel.target :as target]
            [malli.core :as m]))

;; =============================================================================
;; CartoPatch ADT
;; =============================================================================

(defadt CartoPatch
  "Closed sum of atomic refactoring operations.
   Composable via concat-patch (monoid).

   Legacy :qn/:file fields remain accepted. New interpreters prefer :target;
   :address carries a hive-shape FormAddress for syntax without a qn."
  [:patch/delete-form    {:qn any? :address any? :file any? :target any?
                          :with-leading-comments? any? :with-section-heading? any?}]
  [:patch/insert-form    {:file string? :body string? :after any? :before any? :target any?}]
  [:patch/replace-form   {:qn any? :address any? :file any? :target any? :new-body string?}]
  [:patch/add-require    {:file string? :ns string? :as any?}]
  [:patch/remove-require {:file string? :ns string?}]
  [:patch/remove-import  {:file string? :class string?}]
  [:patch/create-file    {:file string? :ns-form string?}]
  [:patch/alias-def      {:file string? :name string? :target-qn string?
                          :visibility any? :anchor-before any? :target any?}]
  [:patch/insert-declare {:file string? :names vector? :after-ns? any?}]
  [:patch/edn-assoc-in   {:file string? :key-path vector? :new-body string?}]
  [:patch/edn-dissoc-in  {:file string? :key-path vector?}]
  [:patch/concat         {:patches vector?}]
  [:patch/empty          {}])

;; =============================================================================
;; Constructors
;; =============================================================================

(declare carto-patch)

(def empty-patch
  "Monoid identity — no operations."
  (carto-patch :patch/empty))

;; =============================================================================
;; Composition (monoid)
;; =============================================================================

(defn concat-patch
  "Combine patches into a single compound patch.
   Flattens nested concats and skips empties.
   Associative: (concat-patch a (concat-patch b c)) = (concat-patch (concat-patch a b) c).
   Identity: (concat-patch empty-patch x) = x."
  [& patches]
  (let [non-empty (into []
                        (comp (filter some?)
                              (remove #(= :patch/empty (:adt/variant %))))
                        patches)]
    (case (count non-empty)
      0 empty-patch
      1 (first non-empty)
      (carto-patch :patch/concat {:patches non-empty}))))

;; =============================================================================
;; Flattening
;; =============================================================================

(defn flatten-patch
  "Concat tree → flat vec of atomic ops.
   No :patch/concat or :patch/empty in result. Preserves ordering."
  [patch]
  (adt-case CartoPatch patch
    :patch/empty         []
    :patch/concat        (into [] (mapcat flatten-patch) (:patches patch))
    :patch/delete-form   [patch]
    :patch/insert-form   [patch]
    :patch/replace-form  [patch]
    :patch/add-require   [patch]
    :patch/remove-require [patch]
    :patch/remove-import  [patch]
    :patch/create-file   [patch]
    :patch/alias-def     [patch]
    :patch/insert-declare [patch]
    :patch/edn-assoc-in   [patch]
    :patch/edn-dissoc-in  [patch]))

;; =============================================================================
;; Query helpers
;; =============================================================================

(defn- qn->file-placeholder
  "Extract the namespace portion of a qualified name as a file-resolution
   placeholder. Actual path resolution requires project context — callers
   should resolve this against the carto index. Returns the qn as-is
   for downstream resolution."
  [qn]
  (when (string? qn)
    (if-let [idx (str/last-index-of qn "/")]
      (subs qn 0 idx)
      qn)))

(defn op-target
  "Return the first-class target embedded in an op, if any can be derived."
  [op]
  (target/coerce-target op))

(defn op-qn
  "Return the full qn an op targets, including dispatch when present."
  [op]
  (or (target/target-full-qn op) (:qn op)))

(defn op-form-name
  "Return the in-file form name an op targets."
  [op]
  (or (target/target-form-name op)
      (target/qn->name (:qn op))))

(defn op-file
  "Return the concrete file carried by an op target or legacy :file."
  [op]
  (or (target/target-file op) (:file op)))

(defn- patch-file
  "Extract the file reference from a single atomic patch.
   Returns a string (file path or qn namespace placeholder), or nil."
  [patch]
  (adt-case CartoPatch patch
    :patch/empty          nil
    :patch/concat         nil
    :patch/delete-form    (or (op-file patch) (qn->file-placeholder (op-qn patch)))
    :patch/insert-form    (:file patch)
    :patch/replace-form   (or (op-file patch) (qn->file-placeholder (op-qn patch)))
    :patch/add-require    (:file patch)
    :patch/remove-require (:file patch)
    :patch/remove-import  (:file patch)
    :patch/create-file    (:file patch)
    :patch/alias-def      (:file patch)
    :patch/insert-declare (:file patch)
    :patch/edn-assoc-in   (:file patch)
    :patch/edn-dissoc-in  (:file patch)))

(defn patch-files
  "Extract the set of all files affected by a patch.
   Includes literal :file fields and namespace placeholders from qualified names.
   Returns a set of strings."
  [patch]
  (into #{} (keep patch-file) (flatten-patch patch)))

(defn patch-count
  "Count atomic operations in a patch (excludes :patch/concat and :patch/empty)."
  [patch]
  (count (flatten-patch patch)))

(defn patch-summary
  "Human-readable summary map of a patch.
   Returns {:ops N :deletes N :inserts N :replaces N
            :requires-added N :requires-removed N
            :files-created N :alias-defs N
            :files-affected #{...}}."
  [patch]
  (let [ops (flatten-patch patch)
        freqs (frequencies (map :adt/variant ops))]
    {:ops               (count ops)
     :deletes           (get freqs :patch/delete-form 0)
     :inserts           (get freqs :patch/insert-form 0)
     :replaces          (get freqs :patch/replace-form 0)
     :requires-added    (get freqs :patch/add-require 0)
     :requires-removed  (get freqs :patch/remove-require 0)
     :imports-removed   (get freqs :patch/remove-import 0)
     :files-created     (get freqs :patch/create-file 0)
     :alias-defs        (get freqs :patch/alias-def 0)
     :edn-assocs        (get freqs :patch/edn-assoc-in 0)
     :edn-dissocs       (get freqs :patch/edn-dissoc-in 0)
     :files-affected    (patch-files patch)}))

(def op-tx-attrs
  {:qn        :carto.op/qn
   :file      :carto.op/file
   :body      :carto.op/body
   :after     :carto.op/after
   :new-body  :carto.op/new-body
   :key-path  :carto.op/key-path
   :ns        :carto.op/ns
   :as        :carto.op/as
   :ns-form   :carto.op/ns-form
   :name      :carto.op/name
   :target-qn :carto.op/target-qn
   :visibility :carto.op/visibility
   :names     :carto.op/names})

(defn op->tx-map
  "Project one atomic patch op into a database transaction map."
  [patch-id idx op]
  (let [op-id [:carto.patch/op patch-id idx]
        base  {:db/id op-id
               :carto.patch/id patch-id
               :carto.op/index idx
               :carto.op/variant (:adt/variant op)}]
    (reduce-kv
     (fn [m op-key tx-attr]
       (if (contains? op op-key)
         (assoc m tx-attr (get op op-key))
         m))
     (cond-> base
       (op-qn op) (assoc :carto.op/qn (op-qn op))
       (op-file op) (assoc :carto.op/file (op-file op)))
     op-tx-attrs)))

(defn patch->tx-data
  "Project a CartoPatch into database transaction maps."
  ([patch]
   (patch->tx-data patch {:patch-id :carto.patch/anonymous}))
  ([patch {:keys [patch-id]
           :or {patch-id :carto.patch/anonymous}}]
   (mapv (fn [idx op]
           (op->tx-map patch-id idx op))
         (range)
         (flatten-patch patch))))

(defn- target-summary
  [op]
  (let [m (target/target->legacy-map op)]
    (when (seq m) m)))

(defn render-preview
  "Render a CartoPatch as a human-readable preview map suitable for MCP tool responses and diff review."
  [patch]
  (let [ops    (flatten-patch patch)
        rendered (mapv
                  (fn [op]
                    (adt-case CartoPatch op
                      :patch/delete-form
                      (cond-> {:op :delete :qn (op-qn op)
                               :description (str "Delete " (op-qn op))}
                        (target-summary op) (assoc :target (target-summary op)))

                      :patch/insert-form
                      {:op :insert :file (:file op)
                       :description (str "Insert form into " (:file op)
                                         (when (:after op)
                                           (str " after " (:after op))))}

                      :patch/replace-form
                      (cond-> {:op :replace :qn (op-qn op)
                               :description (str "Replace " (op-qn op))}
                        (target-summary op) (assoc :target (target-summary op)))

                      :patch/add-require
                      {:op :add-require :file (:file op) :ns (:ns op)
                       :description (str "Add require [" (:ns op)
                                         (when (:as op)
                                           (str " :as " (:as op)))
                                         "] to " (:file op))}

                      :patch/remove-require
                      {:op :remove-require :file (:file op) :ns (:ns op)
                       :description (str "Remove require " (:ns op)
                                         " from " (:file op))}

                      :patch/remove-import
                      {:op :remove-import :file (:file op) :class (:class op)
                       :description (str "Remove import " (:class op)
                                         " from " (:file op))}

                      :patch/create-file
                      {:op :create-file :file (:file op)
                       :description (str "Create " (:file op))}

                      :patch/alias-def
                      {:op :alias :file (:file op) :name (:name op)
                       :description (str "Alias " (:name op)
                                         " -> " (:target-qn op)
                                         " in " (:file op))}

                      :patch/insert-declare
                      {:op :insert-declare :file (:file op)
                       :description (str "Insert (declare "
                                         (clojure.string/join " " (:names op))
                                         ") into " (:file op))}
                      :patch/edn-assoc-in
                      {:op :edn-assoc-in :file (:file op) :key-path (:key-path op)
                       :description (str "Assoc EDN " (pr-str (:key-path op))
                                         " in " (:file op))}
                      :patch/edn-dissoc-in
                      {:op :edn-dissoc-in :file (:file op) :key-path (:key-path op)
                       :description (str "Dissoc EDN " (pr-str (:key-path op))
                                         " from " (:file op))}

                      :patch/empty   nil
                      :patch/concat  nil))
                  ops)
        rendered   (filterv some? rendered)
        files      (into #{} (keep :file) rendered)
        op-count   (count rendered)
        file-count (count files)
        warnings   (cond-> []
                     (> op-count 20)
                     (conj (str "Large patch: " op-count " operations"))
                     (> file-count 5)
                     (conj (str "Touches " file-count " files")))]
    {:summary       (patch-summary patch)
     :operations    rendered
     :files-touched files
     :warnings      warnings}))

(def CartoPatchVariant
  "Closed set of CartoPatch ADT variant tags."
  [:enum :patch/delete-form :patch/insert-form :patch/replace-form
   :patch/add-require :patch/remove-require :patch/remove-import
   :patch/create-file :patch/edn-assoc-in :patch/edn-dissoc-in
   :patch/alias-def :patch/insert-declare :patch/concat :patch/empty])

(def AtomicPatchVariant
  "Variant tags of atomic ops — excludes :patch/concat and :patch/empty."
  [:enum :patch/delete-form :patch/insert-form :patch/replace-form
   :patch/add-require :patch/remove-require :patch/remove-import
   :patch/create-file :patch/edn-assoc-in :patch/edn-dissoc-in
   :patch/alias-def :patch/insert-declare])

(def CartoPatchSchema
  "Any CartoPatch ADT value. Open map — per-variant fields vary."
  [:map {:closed false}
   [:adt/variant CartoPatchVariant]
   [:adt/type [:= :CartoPatch]]])

(def AtomicPatchOp
  "A flattened atomic patch op — never :patch/concat or :patch/empty."
  [:map {:closed false}
   [:adt/variant AtomicPatchVariant]
   [:adt/type [:= :CartoPatch]]])

(def PatchOp
  "Any op/spec map an op helper reads: the legacy :qn/:file fields or an
   embedded :target. Open, every key optional."
  [:map
   [:qn {:optional true} [:maybe :string]]
   [:file {:optional true} [:maybe :string]]
   [:target {:optional true} [:maybe :map]]])

(def PatchSummary
  "The counts `patch-summary` returns."
  [:map
   [:ops :int] [:deletes :int] [:inserts :int] [:replaces :int]
   [:requires-added :int] [:requires-removed :int] [:imports-removed :int]
   [:files-created :int] [:alias-defs :int] [:edn-assocs :int]
   [:edn-dissocs :int] [:files-affected [:set :string]]])

(def TxMap
  "One op projected to a transaction map."
  [:map
   [:db/id [:tuple [:= :carto.patch/op] :any :int]]
   [:carto.patch/id :any]
   [:carto.op/index :int]
   [:carto.op/variant :keyword]])

(def RenderedOp
  "One op of a preview."
  [:map [:op :keyword] [:description :string]])

(def Preview
  "What `render-preview` returns."
  [:map
   [:summary PatchSummary]
   [:operations [:vector RenderedOp]]
   [:files-touched [:set :any]]
   [:warnings [:vector :string]]])

(m/=> op-target [:=> [:cat [:maybe PatchOp]] [:maybe target/CodeTargetSchema]])

(m/=> op-qn [:=> [:cat [:maybe PatchOp]] [:maybe :string]])

(m/=> op-form-name [:=> [:cat [:maybe PatchOp]] [:maybe :string]])

(m/=> op-file [:=> [:cat [:maybe PatchOp]] [:maybe :string]])

(m/=> patch-files [:=> [:cat CartoPatchSchema] [:set :string]])

(m/=> patch-count [:=> [:cat CartoPatchSchema] [:int {:min 0}]])

(m/=> patch-summary [:=> [:cat CartoPatchSchema] PatchSummary])

(m/=> op->tx-map [:=> [:cat :any :int AtomicPatchOp] TxMap])

(m/=> patch->tx-data [:function
                      [:=> [:cat CartoPatchSchema] [:vector TxMap]]
                      [:=> [:cat CartoPatchSchema [:map [:patch-id {:optional true} :any]]]
                       [:vector TxMap]]])

(m/=> render-preview [:=> [:cat CartoPatchSchema] Preview])

(m/=> concat-patch [:=> [:cat [:* [:maybe CartoPatchSchema]]] CartoPatchSchema])

(m/=> flatten-patch [:=> [:cat CartoPatchSchema] [:vector AtomicPatchOp]])
