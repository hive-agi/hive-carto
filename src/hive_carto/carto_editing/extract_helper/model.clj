;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.extract-helper.model
  "Domain values and validation for shared-helper extraction."
  (:require [clojure.string :as str]))

(def CallerRewrite
  [:map {:closed true}
   [:qn :string]
   [:file :string]
   [:new-body :string]])

(def DuplicateDefinition
  [:map {:closed true}
   [:qn :string]
   [:file :string]])

(def ExtractHelperRequest
  [:map {:closed false}
   [:target-ns :string]
   [:target-file :string]
   [:helper-body :string]
   [:caller-rewrites [:vector CallerRewrite]]
   [:delete-qns [:vector DuplicateDefinition]]
   [:target-exists? {:optional true} [:maybe :boolean]]
   [:require-as {:optional true} [:maybe :string]]])

(defrecord ExtractHelperIntent
    [target-ns target-file helper-body caller-rewrites delete-qns
     target-exists? require-as])

(defrecord ExtractHelperPlan
    [patch target caller-rewrites definitions-deleted requires-added preview])

(defn present-string?
  "True when `value` is a nonblank string."
  [value]
  (and (string? value) (not (str/blank? value))))

(defn caller-rewrite?
  "True when a caller rewrite names its source form, source file, and replacement."
  [{:keys [qn file new-body]}]
  (every? present-string? [qn file new-body]))

(defn duplicate-definition?
  "True when a duplicate definition identifies its form and source file."
  [{:keys [qn file]}]
  (every? present-string? [qn file]))

(defn intent
  "Construct the domain intent from command data."
  [params]
  (map->ExtractHelperIntent
   (select-keys params [:target-ns :target-file :helper-body :caller-rewrites
                        :delete-qns :target-exists? :require-as])))

(defn invalid-intent
  "First command-field violation, or nil for a plan-ready intent."
  [intent]
  (let [required-fields [[:target-ns present-string?]
                         [:target-file present-string?]
                         [:helper-body present-string?]]
        missing-field   (some (fn [[field valid?]]
                                (when-not (valid? (get intent field)) field))
                              required-fields)
        rewrites        (:caller-rewrites intent)
        deletes         (:delete-qns intent)]
    (cond
      missing-field
      {:field missing-field}

      (not (seq rewrites))
      {:field :caller-rewrites}

      (not-every? caller-rewrite? rewrites)
      {:field :caller-rewrites :reason :invalid-rewrite}

      (not (seq deletes))
      {:field :delete-qns}

      (not-every? duplicate-definition? deletes)
      {:field :delete-qns :reason :invalid-delete}

      :else nil)))

(defn plan-data
  "Serializable public projection of an ExtractHelperPlan."
  [plan]
  (into {} plan))
