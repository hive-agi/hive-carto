;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.orphaned-schema
  "Detector: function-schema forms whose subject has no resolving defn.

   A `(m/=> subj ...)` / `(s/fdef subj ...)` form bound to `subj` is
   orphaned when `subj` names nothing — typically a schema left behind
   after its defn was moved or renamed. Since schema forms are nameless
   (unindexed by carto), enumeration reads scope source files directly.
   A subject is a live orphan only when it is defined in NEITHER its own
   file NOR the KG index — the same-file check suppresses index-staleness
   false positives."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]))

(defn- scope-files
  "Distinct source files carto has indexed under `scope`."
  [scope]
  (into #{}
        (keep :file)
        (rescue [] (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 5000}))))

(defn- resolves?
  "True when `qn` names an indexed def in `scope`."
  [qn scope]
  (rescue false (boolean (seq (cq/carto-definition {:qn qn :scope scope})))))

(defn- head-str [{:keys [head-alias head-name]}]
  (str (when head-alias (str head-alias "/")) head-name))

(defn- file-orphans
  "Orphaned-schema findings for one already-slurped source file `src`.

   The subject qn comes from the satellite's OWN resolution against this file's
   ns form, so `alias/f` is checked against the fn in the aliased namespace
   instead of against a fabricated same-file name that resolved nowhere and
   reported every cross-file contract as an orphan.

   A satellite whose subject resolves to NOTHING (`:unresolved` — a qualifier
   the ns form never declares) is silence, not a finding: there is no qn to
   report, and the repair is a require, not a schema deletion.

   The local name census (`defined-names` + `declared-names`) suppresses a
   finding whatever the link says. That is both the index-staleness guard and
   the shadowing guard: a file that declares the name owns it, even when the
   ns form :refers the same name from elsewhere.

   Beyond the canonical five, a row carries the satellite's own coordinates
   and source — `:schema-head`, `:schema-alias`, `:schema-col`,
   `:schema-text`, `:schema-props` — which is what addresses the schema form
   rather than its subject."
  [scope file src]
  (let [file-ns (as/source-ns src)
        local   (into (as/defined-names src) (as/declared-names src))]
    (into []
          (keep (fn [{:keys [subject subject-qn link line col head-alias head-name text props]
                      :as   info}]
                  (when (and subject-qn (not= :unresolved link))
                    (when-not (or (contains? local subject)
                                  (resolves? subject-qn scope))
                      (cond-> {:qn          subject-qn
                               :file        file
                               :line        line
                               :subject     subject
                               :schema-head head-name
                               :reason      (str "orphaned schema: (" (head-str info) " "
                                                 subject " …) has no resolving defn")
                               :confidence  0.8}
                        head-alias (assoc :schema-alias head-alias)
                        col        (assoc :schema-col col)
                        text       (assoc :schema-text text)
                        props      (assoc :schema-props props)
                        file-ns    (assoc :file-ns file-ns))))))
          (as/all-schemas src))))

(defn row->smell
  "Project a detector row to the `:orphaned-schema` :hive.formula/smell the
   rule-chain consumes. nil when the row lacks the satellite's own
   coordinates — the repair addresses the SCHEMA form, whose subject by
   definition resolves to nothing, so line/col/text are the only handle on it.

   Unlike every other Class-B row this one is NOT coordinate-only: the
   satellite's own text is carried through, because `formulas.hydrate` cannot
   fetch a source for a qn that resolves nowhere."
  [{:keys [qn file line schema-col schema-text schema-head subject]}]
  (when (and (string? qn) (string? file) (string? subject)
             (string? schema-text) (not (str/blank? schema-text))
             (contains? #{"=>" "fdef"} (str schema-head))
             (integer? line) (pos? line)
             (integer? schema-col) (pos? schema-col))
    {:kind        :orphaned-schema
     :qn          qn
     :file        file
     :line        line
     :subject     subject
     :schema-head (str schema-head)
     :schema-col  schema-col
     :schema-text schema-text}))

(defn run-fn
  "Detector entry-point. Enumerates scope source files and flags every
   function-schema form whose subject resolves to no defn.

   `params` honors :scope (str, required). :limit / :min-confidence are
   applied post-hoc by the dispatcher."
  [{:keys [scope]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (into []
            (mapcat (fn [file]
                      (rescue []
                        (let [src (slurp file)]
                          (when (or (str/includes? src "=>")
                                    (str/includes? src "fdef"))
                            (file-orphans scope' file src))))))
            (scope-files scope')))))

(core/register!
 :orphaned-schema
 {:name        "orphaned-schema"
  :description (str "Flag (m/=> subj …) / (s/fdef subj …) function-schema "
                    "forms whose subject resolves to no defn — a schema "
                    "orphaned after its target was moved or renamed.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{}
                :relations           #{}
                :params-keys         #{:scope}}})
