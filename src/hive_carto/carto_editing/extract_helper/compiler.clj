;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.extract-helper.compiler
  "Pure CartoPatch compiler for shared-helper extraction."
  (:require [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.extract-helper.model :as model]
            [malli.core :as m]))

(defn- op-preview
  [op]
  (cond-> {:op (some-> (:adt/variant op) name)}
    (:qn op)       (assoc :qn (:qn op))
    (:file op)     (assoc :file (:file op))
    (:body op)     (assoc :body (:body op))
    (:new-body op) (assoc :new-body (:new-body op))
    (:ns op)       (assoc :ns (:ns op))
    (:as op)       (assoc :as (:as op))
    (:ns-form op)  (assoc :ns-form (:ns-form op))))

(defn preview
  "Render every atomic operation, retaining source bodies for review."
  [carto-patch]
  {:summary       (patch/patch-summary carto-patch)
   :operations    (mapv op-preview (patch/flatten-patch carto-patch))
   :files-touched (vec (sort (patch/patch-files carto-patch)))})

(defn- create-target-file-op
  [{:keys [target-file target-ns]} target-exists?]
  (when-not target-exists?
    (patch/carto-patch :patch/create-file
                       {:file target-file
                        :ns-form (str "(ns " target-ns ")\n")})))

(defn- insert-helper-op
  [{:keys [target-file helper-body before]}]
  (patch/carto-patch :patch/insert-form
                     {:file target-file :body helper-body :after nil :before before}))

(defn- caller-require-ops
  [{:keys [target-file target-ns require-as caller-rewrites]}]
  (let [source-files (->> caller-rewrites (map :file) distinct sort)]
    (mapv #(patch/carto-patch :patch/add-require
                              (cond-> {:file % :ns target-ns}
                                (model/present-string? require-as)
                                (assoc :as require-as)))
          (remove #{target-file} source-files))))

(defn- caller-rewrite-ops
  [{:keys [caller-rewrites]}]
  (mapv #(patch/carto-patch :patch/replace-form
                            {:qn (:qn %) :file (:file %) :new-body (:new-body %)})
        caller-rewrites))

(defn- duplicate-delete-ops
  [{:keys [delete-qns]}]
  (mapv #(patch/carto-patch :patch/delete-form
                            {:qn (:qn %) :file (:file %)})
        delete-qns))

(defn compile-plan
  "Compile resolved ExtractHelperIntent plus target state into a domain plan."
  [intent target-exists?]
  (let [require-ops (caller-require-ops intent)
        carto-patch (apply patch/concat-patch
                           (concat (keep identity [(create-target-file-op intent target-exists?)
                                                   (insert-helper-op intent)])
                                   require-ops
                                   (caller-rewrite-ops intent)
                                   (duplicate-delete-ops intent)))]
    (model/map->ExtractHelperPlan
     {:patch               carto-patch
      :target              {:ns (:target-ns intent)
                            :file (:target-file intent)
                            :created? (not target-exists?)}
      :caller-rewrites     (count (:caller-rewrites intent))
      :definitions-deleted (count (:delete-qns intent))
      :requires-added      (count require-ops)
      :preview             (preview carto-patch)})))

(m/=> preview [:=> [:cat patch/CartoPatchSchema] :map])
(m/=> compile-plan [:=> [:cat :map :boolean] :map])
