;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.patch-build
  "CartoPatch builders: create-file, insert, delete, add-require,
   alias-def, source-declare, target-declare.

   All pure — produce patch data, no FS writes."
  (:require [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.plan.alias :as plan-alias]
            [hive-carto.artisan.carto.plan.ns-form :as ns-form]
            [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]
            [malli.core :as m]))

(defn build-create-file-patch
  "Build :patch/create-file for the target namespace file."
  [target-file target-ns required-nses]
  (patch/carto-patch :patch/create-file
                     {:file    target-file
                      :ns-form (ns-form/build-ns-form target-ns required-nses)}))

(defn build-insert-patches
  "Build :patch/insert-form patches for each resolved form into target file.
   Publicizes forms when visibility is :public."
  [resolved-forms target-file visibility]
  (mapv (fn [{:keys [form-text]}]
          (let [body (if (= visibility :public)
                       (ns-refs/publicize-form form-text)
                       form-text)]
            (patch/carto-patch :patch/insert-form
                               {:file  target-file
                                :body  body
                                :after nil})))
        resolved-forms))

(defn build-delete-patches
  "Build :patch/delete-form patches for each resolved form from source files."
  [resolved-forms]
  (mapv (fn [{:keys [qn file]}]
          (patch/carto-patch :patch/delete-form (cond-> {:qn qn}
                                                  file (assoc :file file))))
        resolved-forms))

(defn build-add-require-patches
  "Build :patch/add-require patches for each source file to require the
   new target ns. The alias is computed PER FILE: starts at
   `ns-refs/derive-alias` and is suffix-disambiguated against the file's
   existing :require aliases so we never emit a duplicate `:as` clause
."
  [source-files target-ns]
  (let [base (ns-refs/derive-alias target-ns)]
    (mapv (fn [file]
            (let [taken (plan-alias/existing-aliases-in-file file)
                  alias (plan-alias/pick-non-colliding-alias base taken)]
              (patch/carto-patch :patch/add-require
                                 {:file file
                                  :ns   target-ns
                                  :as   alias})))
          source-files)))

(defn resolved-form->alias-patch
  "Build a :patch/alias-def patch for a single resolved form, preserving
   its visibility so previously-public vars stay public in the source shim."
  [{:keys [qn file form-text]} target-ns]
  (let [fn-name    (plan-alias/qn->short-name qn)
        visibility (plan-alias/form-text-visibility form-text)]
    (patch/carto-patch :patch/alias-def
                       {:file       file
                        :name       fn-name
                        :target-qn  (str target-ns "/" fn-name)
                        :visibility visibility})))

(defn source-file-declare-patch
  "Build a :patch/insert-declare patch for one source file, listing every
   moved form's short-name so alias-def shims at EOF resolve."
  [[file forms]]
  (patch/carto-patch :patch/insert-declare
                     {:file      file
                      :names     (mapv plan-alias/resolved-form->short-name forms)
                      :after-ns? true}))

(defn build-alias-def-patches
  "Build :patch/alias-def patches to leave forwarding aliases in source files.
   Preserves the original form's visibility so previously-public vars stay
   public in the shim (external callers keep resolving).
   Only emitted when alias-mode is :def-private.

   The 3-arity takes `needed?`, a predicate over a resolved form (see
   `plan-alias/alias-needed?`): only forms it accepts get an alias, so an
   extraction no longer leaves forwarding aliases nobody uses."
  ([resolved-forms target-ns]
   (build-alias-def-patches resolved-forms target-ns (constantly true)))
  ([resolved-forms target-ns needed?]
   (into [] (comp (filter needed?)
                  (map #(resolved-form->alias-patch % target-ns)))
         resolved-forms)))

(defn build-source-declare-patches
  "Build :patch/insert-declare patches for each source file touched by the
   extraction, listing the moved qn short-names. The declare is inserted
   right after each source file's ns form so the alias-def shims appended
   at EOF resolve without forward-reference compile errors."
  [resolved-forms]
  (mapv source-file-declare-patch (group-by :file resolved-forms)))

(defn build-target-declare-patch
  "Build :patch/insert-declare for the target file so intra-cluster forward
   references between moved forms compile even when insertion order is not
   topo-sorted."
  [resolved-forms target-file]
  (patch/carto-patch :patch/insert-declare
                     {:file      target-file
                      :names     (mapv plan-alias/resolved-form->short-name resolved-forms)
                      :after-ns? true}))

(def ^:private Forms
  [:sequential plan-alias/ResolvedForm])

(def ^:private Patches
  [:vector patch/AtomicPatchOp])

(m/=> build-create-file-patch [:=> [:cat :any :any :any] patch/AtomicPatchOp])

(m/=> build-insert-patches [:=> [:cat Forms :any :any] Patches])

(m/=> build-delete-patches [:=> [:cat Forms] Patches])

(m/=> build-add-require-patches [:=> [:cat [:or [:sequential :any] [:set :any]] :string] Patches])

(m/=> resolved-form->alias-patch [:=> [:cat plan-alias/ResolvedForm :any] patch/AtomicPatchOp])

(m/=> source-file-declare-patch [:=> [:cat [:tuple :any Forms]] patch/AtomicPatchOp])

(m/=> build-alias-def-patches [:function
                               [:=> [:cat Forms :any] Patches]
                               [:=> [:cat Forms :any [:fn {:gen/return (constantly true)} ifn?]]
                                Patches]])

(m/=> build-source-declare-patches [:=> [:cat Forms] Patches])

(m/=> build-target-declare-patch [:=> [:cat Forms :any] patch/AtomicPatchOp])

;; =============================================================================
;; Main Composite
;; =============================================================================

