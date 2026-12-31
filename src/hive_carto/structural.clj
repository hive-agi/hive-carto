;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.structural
  "Facade — source-structure reads for every hive-carto consumer.

   Each fn installs hive-carto's own hive-shape-backed :IStructural provider
   on first use unless one is already registered, then delegates to
   hive-contracts.registry. Callers therefore work with no host boot, which
   is what a bare test JVM has.

   Arities mirror hive-contracts.ports/IStructural. Every fn answers nil when
   the structure cannot be produced."
  (:require [hive-contracts.registry :as reg]
            [hive-carto.contracts-provider :as provider]
            [malli.core :as m]))

(defn ensure-provider!
  "Install hive-carto's :IStructural provider unless one is registered.
   Idempotent; safe to call on every read."
  []
  (when-not (reg/registered? :IStructural)
    (provider/register-providers!))
  nil)

(defn outline
  "params is {:file str} or {:source str}. Outline map, {:error str}, or nil."
  [params]
  (ensure-provider!)
  (reg/outline params))

(defn ns-declaration
  "Parsed ns form map for {:file str} or {:source str}, or nil."
  [params]
  (ensure-provider!)
  (reg/ns-declaration params))

(defn extract-form
  "Matched form map, or nil."
  [params]
  (ensure-provider!)
  (reg/extract-form params))

(defn file-outline
  "Outline of a source STRING (no IO). Map, or nil."
  [source]
  (ensure-provider!)
  (reg/file-outline source))

(defn discover-source-roots
  "Coll of existing source-root paths under project-dir, or nil."
  [project-dir]
  (ensure-provider!)
  (reg/discover-source-roots project-dir))

(defn guess-project-dir
  "Best-effort absolute project dir for scope, or nil."
  [scope]
  (ensure-provider!)
  (reg/guess-project-dir scope))

(defn parse-qn
  "[ns-part fn-part] or [ns-part fn-part dispatch], or nil."
  [qn]
  (ensure-provider!)
  (reg/parse-qn qn))

(defn resolve-ns-to-file
  "Absolute file path backing ns-part, or nil."
  ([ns-part project-dir]
   (ensure-provider!)
   (reg/resolve-ns-to-file ns-part project-dir))
  ([ns-part project-dir roots]
   (ensure-provider!)
   (reg/resolve-ns-to-file ns-part project-dir roots)))

;; =============================================================================
;; Contracts
;; =============================================================================

;; The facade forwards to whatever :IStructural provider is registered, so the
;; outputs are stated as loosely as the port promises: a map, a string, or nil.

(def StructuralParams
  "The params map the outline/ns-declaration/extract-form reads take: a
   `:file` path or a `:source` string, plus the provider's own keys."
  [:map {:closed false}
   [:file {:optional true} :string]
   [:source {:optional true} :string]])

(m/=> ensure-provider! [:=> :cat :nil])
(m/=> outline [:=> [:cat StructuralParams] [:maybe :map]])
(m/=> ns-declaration [:=> [:cat StructuralParams] [:maybe :map]])
(m/=> extract-form [:=> [:cat StructuralParams] [:maybe :map]])
(m/=> file-outline [:=> [:cat [:maybe :string]] [:maybe :map]])
(m/=> discover-source-roots [:=> [:cat [:maybe :string]] [:maybe [:sequential :string]]])
(m/=> guess-project-dir [:=> [:cat [:maybe :string]] [:maybe :string]])
(m/=> parse-qn [:=> [:cat [:maybe :string]] [:maybe [:vector [:maybe :string]]]])
(m/=> resolve-ns-to-file [:function
                          [:=> [:cat :string :string] [:maybe :string]]
                          [:=> [:cat :string :string [:sequential :string]] [:maybe :string]]])
