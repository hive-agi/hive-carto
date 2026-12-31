;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.ns-form
  "Pure libspec + ns-form rendering. No IO."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.plan.ns-refs :as ns-refs]
            [malli.core :as m]))

(defn libspec-str
  "Render a require-map as a libspec vector string.
   Shape: {:ns fq :as alias|nil :refer [syms]|nil}.
   Alias defaults to last segment of fq when missing AND no refer-only.

   TOTAL: builds the string directly and never parses it, so an :ns or :as
   carrying a delimiter is rendered verbatim for the caller's own gate to
   refuse. Not delegated; an earlier design decision."
  [{:keys [ns as refer]}]
  (let [alias (or as
                  (when-not (seq refer)
                    (last (str/split ns #"\."))))]
    (cond-> (str "[" ns)
      alias       (str " :as " alias)
      (seq refer) (str " :refer [" (str/join " " refer) "]")
      true        (str "]"))))

(defn sort-key-for-require
  "Sort key: by :ns string."
  [req-map]
  (:ns req-map))

(defn build-ns-form
  "Build a namespace declaration form string for the target file.
   Includes requires derived from the extracted forms' namespace references.

   required-reqs is a collection of require-map entries
   {:ns fq :as alias|nil :refer [syms]|nil}, OR a collection of bare strings
   (back-compat: treated as {:ns s} with derived alias)."
  [target-ns required-reqs]
  (let [normalized (mapv (fn [r]
                           (if (string? r)
                             {:ns r :as (ns-refs/derive-alias r)}
                             r))
                         required-reqs)
        requires (when (seq normalized)
                   (str "\n  (:require "
                        (str/join "\n            "
                                  (map libspec-str
                                       (sort-by sort-key-for-require normalized)))
                        ")"))]
    (str "(ns " target-ns
         (or requires "")
         ")")))

(def RequireSpec
  "A require-map as libspec-str renders it. :ns must be a string: the alias
   default splits it."
  [:map
   [:ns :string]
   [:as {:optional true} [:maybe :string]]
   [:refer {:optional true} [:maybe [:or [:sequential :string] [:set :string]]]]])

(m/=> libspec-str [:=> [:cat RequireSpec] [:re #"^\[[\s\S]*\]$"]])

(m/=> sort-key-for-require [:=> [:cat [:maybe :map]] :any])

(m/=> build-ns-form [:=> [:cat :any [:maybe [:or [:sequential [:or :string RequireSpec]]
                                              [:set [:or :string RequireSpec]]]]]
                     [:re #"^\(ns [\s\S]*\)$"]])

;; =============================================================================
;; Patch Builders (per-step)
;; =============================================================================

