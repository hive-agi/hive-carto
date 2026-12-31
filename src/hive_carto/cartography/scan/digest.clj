;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.digest
  "Pure hashing / identity / signature primitives for the scan pipeline —
   the data/calculation floor of the scanner. No IO, no state.

     - sha256            content-addressed SHA-256 hex digest
     - generate-entry-id canonical snippet UUID (identity = (qname, project-id))
     - form->signature   structural signature of a parsed form"
  (:require [clojure.string :as str]
            [hive-contracts.registry :as contracts]
            [hive-carto.cartography.identity :as cid]
            [malli.core :as m]
            [hive-shape.parse.forms :as shape-forms])
  (:import [java.security MessageDigest]))

(defn sha256
  "Compute SHA-256 hex digest of a string. Pure."
  [^String s]
  (let [digest (MessageDigest/getInstance "SHA-256")
        bytes  (.digest digest (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" %) bytes))))

(defn generate-entry-id
  "Compute the canonical UUID for a carto snippet identified by (qn, scope).

   Identity is `(qname, project-id)`; content is volatile metadata. Same
   inputs always yield the same UUID across re-scans, processes, machines.
   KG edges (`:kg-edge/from`, `:kg-edge/to`) reference these UUIDs, so a
   stable identity is what keeps edges valid when fn bodies change.

   Delegates to `hive-carto.cartography.identity/canonical-id`. The
   implementation is UUID v5 (SHA-1 namespaced) under a frozen carto
   namespace UUID — see that ns for the full contract.

   Historical note: prior to this change the fn returned a fresh
   `(str (random-uuid))` per call, so every re-scan minted a new id and
   orphaned every KG edge that referenced the previous one. That bug
   produced 68 duplicate qdrant entries for `scan-project!` in
   hive-knowledge before being root-caused 2026-05-03."
  [qname project-id]
  (cid/canonical-id qname project-id))

(defn form->signature
  "Compress a form to its structural signature.
   Uses aggressive-filter on the body-str, falls back to formatted sig."
  [form]
  (if-let [body (:body-str form)]
    (let [compressed (contracts/aggressive-filter body :clojure)]
      (if (str/blank? compressed)
        ;; Fallback: construct from metadata
        (str "(" (name (or (:type form) :def)) " " (:name form)
             (when (seq (:arities form))
               (str " " (pr-str (first (:arities form)))))
             ")")
        compressed))
    ;; No body — construct from metadata
    (str "(" (name (or (:type form) :def)) " " (:name form)
         (when (seq (:arities form))
           (str " " (pr-str (first (:arities form)))))
         ")")))

;; =============================================================================
;; Form identity — qn synthesis
;; =============================================================================

(defn form->qn
  "Preferred semantic address for an outlined form under ns-name."
  [ns-name form]
  (or (shape-forms/primary-form-address ns-name form)
      (str ns-name "/" (:name form))))

(def Sha256Hex
  "64-char lowercase hex SHA-256 digest."
  [:re #"^[0-9a-f]{64}$"])

(def CanonicalIdStr
  "Canonical UUID (v5) in lowercase string form."
  [:re #"^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$"])

(def OutlineForm
  "Parsed outline node for one top-level form, as produced by the scan parser."
  [:map {:closed false}
   [:name {:optional true} [:maybe :string]]
   [:type {:optional true} [:maybe :keyword]]
   [:dispatch {:optional true} [:maybe :string]]
   [:body-str {:optional true} [:maybe :string]]
   [:arities {:optional true} [:maybe [:sequential :any]]]
   [:private? {:optional true} [:maybe :boolean]]
   [:line {:optional true} [:maybe :int]]
   [:docstring {:optional true} [:maybe :string]]])

(m/=> sha256 [:=> [:cat :string] Sha256Hex])

(m/=> generate-entry-id [:=> [:cat :string [:maybe [:or :string :keyword]]] CanonicalIdStr])

(m/=> form->signature [:=> [:cat OutlineForm] [:string {:min 1}]])

(m/=> form->qn [:=> [:cat :string OutlineForm] [:string {:min 1}]])
