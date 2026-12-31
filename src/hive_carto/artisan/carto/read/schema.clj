;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.schema
  "carto schemas-of: the attached-schema (`:has-schema`) satellites for a qn.

   SCHEMA-AA-5 read surface. Resolves the qn to its snippet entry-id(s), then
   pulls the outgoing `:has-schema` edges — WITH their `:schema-*` payload —
   straight from the :carto slot, so an agent asking about a fn sees its malli/
   spec contract from the graph instead of re-parsing source. The generic edge
   helpers project a fixed attr set that omits the payload, so this reads the
   slot directly.

   Both directions are served, because a satellite and its subject need not
   share a file: `schemas-of` answers \"what contracts does this fn carry\"
   (subject -> satellites), `schemas-in-file` answers \"whose contracts does
   this file declare\" (satellite -> subjects) — the question a file being
   refactored has to ask before its satellites are moved or stripped. Each row
   carries the satellite's own file/line/col, so it can be addressed and not
   merely read."
  (:require [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.candidate.contract-density :as density]))

(def ^:private satellite-pull
  "Attrs a satellite row projects: the contract payload plus the coordinates
   that make the satellite form itself addressable."
  '[:kg-edge/schema-head :kg-edge/schema-text :kg-edge/schema-subject
    :kg-edge/to :kg-edge/file :kg-edge/line :kg-edge/col])

(defn- satellite-query
  "Slot datalog for `:has-schema` edges bound by `bind-clause` (e.g.
   `'[?e :kg-edge/from ?n]`) with `in-binding` its input, scope-filtered when
   `scoped?`.

   Built as data rather than written out per direction so BOTH directions pull
   the same `satellite-pull` attrs — a satellite row cannot gain a coordinate
   in one direction and silently lack it in the other."
  [in-binding bind-clause scoped?]
  (vec (concat [:find (list 'pull '?e satellite-pull)
                :in '$ in-binding]
               (when scoped? ['[?scope ...]])
               [:where bind-clause
                '[?e :kg-edge/relation :has-schema]]
               (when scoped? ['[?e :kg-edge/scope ?scope]]))))

(defn satellite-provenance
  "Provenance of one satellite's source `text`: :declared or :inferred, or nil
   when the text names no contract the classifier can read.

   One definition of the rule: this reads the malli properties through
   `contract-density/contract-provenance`, the same classifier the density
   report uses, so `carto schema` and `contract density` cannot disagree on
   what is inferred. A satellite binding several subjects keeps the
   strongest (declared beats inferred), as that classifier does."
  [text]
  (let [ps (vals (density/contract-provenance text))]
    (cond
      (empty? ps)            nil
      (some #{:declared} ps) :declared
      :else                  :inferred)))

(defn- satellite-row
  "One pulled `:has-schema` edge as a satellite row. Coordinate keys are present
   only when the edge carries them; an edge written before satellites became
   addressable has none, and a nil coordinate must not read as a real position.

   Every row says WHO wrote its contract: `:provenance` is :declared (by hand)
   or :inferred (installed by mallify or another provider), and an inferred row
   also carries `:provisional? true`, so a reader tells a spine from a stub
   without parsing `:text`. A text the classifier cannot read carries no
   `:provenance` rather than a guessed one."
  [e]
  (let [prov (satellite-provenance (:kg-edge/schema-text e))]
    (cond-> {:head    (:kg-edge/schema-head e)
             :text    (:kg-edge/schema-text e)
             :subject (:kg-edge/schema-subject e)}
      (:kg-edge/file e)  (assoc :file (:kg-edge/file e))
      (:kg-edge/line e)  (assoc :line (:kg-edge/line e))
      (:kg-edge/col e)   (assoc :col (:kg-edge/col e))
      prov               (assoc :provenance prov)
      (= :inferred prov) (assoc :provisional? true))))

(defn provenance-summary
  "How many of `rows` (satellite rows) are :declared and how many :inferred,
   plus a hint when any is inferred. Uses the density report's vocabulary, so
   the two gauges read the same."
  [rows]
  (let [freq     (frequencies (keep :provenance rows))
        declared (get freq :declared 0)
        inferred (get freq :inferred 0)]
    (cond-> {:declared declared :inferred inferred}
      (pos? inferred)
      (assoc :hint (str inferred " inferred contract(s) are PROVISIONAL: machine-written,"
                        " not a human's word. See `contract density :with-inferable? true`.")))))

(defn schemas-of
  "Attached-schema satellites for `qn` as [{:head :text :subject :file :line
   :col} …], in satellite order (by `:to` id). `[]` when the qn has no carto
   entry or carries no schema. Scope-filtered when `scope` resolves to a scope
   bucket; falls back to an unscoped slot query otherwise (mirrors
   `carto-edges-grouped`).

   A satellite written in ANOTHER file than its subject is included: the edge
   is keyed on the subject's entry-id however far away its contract lives, and
   the row's `:file` is the satellite's, not the subject's."
  [{:keys [qn scope]}]
  (let [ids (edges/entry-ids-of (resolve/resolve-qn-raw qn scope))]
    (if (empty? ids)
      []
      (let [scopes  (:scopes (resolve/resolve-scope scope))
            scoped? (boolean (seq scopes))
            q       (satellite-query '[?n ...] '[?e :kg-edge/from ?n] scoped?)
            rows    (if scoped?
                      (edges/carto-slot-query q [(vec ids) (vec scopes)])
                      (edges/carto-slot-query q [(vec ids)]))]
        (->> (or rows [])
             (map first)
             (sort-by :kg-edge/to)
             (mapv satellite-row))))))

(defn schemas-in-file
  "The satellite -> subject direction: every `:has-schema` satellite WRITTEN in
   `file`, as [{:head :text :subject :file :line :col} …] ordered by position.

   `schemas-of` answers what contracts a fn carries; this answers whose
   contracts a file declares — the question a file being refactored must ask,
   since a satellite it holds may bind a subject that lives somewhere else
   entirely and would otherwise be moved or stripped blind.

   `[]` when `file` is not a string or holds no satellite. Scope-filtered when
   `scope` resolves to a scope bucket, exactly as `schemas-of`."
  [{:keys [file scope]}]
  (if-not (string? file)
    []
    (let [scopes  (:scopes (resolve/resolve-scope scope))
          scoped? (boolean (seq scopes))
          q       (satellite-query '?f '[?e :kg-edge/file ?f] scoped?)
          rows    (if scoped?
                    (edges/carto-slot-query q [file (vec scopes)])
                    (edges/carto-slot-query q [file]))]
      (->> (or rows [])
           (map first)
           (sort-by (juxt :kg-edge/line :kg-edge/col :kg-edge/to))
           (mapv satellite-row)))))
