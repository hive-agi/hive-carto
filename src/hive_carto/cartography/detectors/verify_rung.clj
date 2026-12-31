;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.verify-rung
  "Detector: classify each public defn by the highest VERIFY-LADDER rung its
   source evidences, and flag those below a target — the codebase 'certainty
   gradient' (CARTO-VERIFY).

   The verify-ladder: ONE malli-style annotation, discharged at escalating
   strengths. This detector reads the EVIDENCE present in source:

     Rung 1  :structural  every public defn (clj-kondo baseline).
     Rung 2  :malli       subject carries an attached (m/=> …) / (s/fdef …)
                          function-schema  (runtime contract + kondo emit).
     Rung 3  :typed       subject carries a Typed Clojure (t/ann …).
     Rung 5  :proof       subject is defined by ansatz (a/defn / a/theorem) —
                          a dependently-typed kernel proof over Mathlib.

   Read-only + pure classification (Stratified: a calculation core under a
   thin detector boundary). Reuses `carto-editing.attached-schema` (the Rung-2
   parser) + one rewrite-clj pass for the alias-qualified heads of Rungs 3/5.
   No carto-store mutation — the rung is materialized on demand; persisting it
   as a carto attribute is a follow-up.

   Public:
     classify-scope  [scope]  → vec of {:qn :file :line :rung :evidence}
     coverage        [scope]  → {:total :by-rung :pct …} gradient
     run-fn          detector; flags public defns below :max-rung (default 2)

   Realizes an earlier bug report. Ladder ref an earlier design decision."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.parse.anchor :as anchor]
            [rewrite-clj.zip :as z]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.artisan.carto.read.callees :as callees]))

(def ladder
  "Verify-ladder rungs weakest→strongest + the evidence that discharges each."
  [{:rung 1 :key :structural :label "structural (clj-kondo baseline)"}
   {:rung 2 :key :malli      :label "malli m/=> function-schema"}
   {:rung 3 :key :typed      :label "Typed Clojure t/ann"}
   {:rung 5 :key :proof      :label "ansatz a/defn dependent proof"}])

(def ^:private rung->label (into {} (map (juxt :rung :label)) ladder))
(def ^:private rung->key   (into {} (map (juxt :rung :key)) ladder))

;; ---------------------------------------------------------------------------
;; Evidence extraction (pure, per source file)
;; ---------------------------------------------------------------------------

(defn qualified-head-subjects
  "Names (strings) of top-level `(alias/head subj …)` forms whose head symbol
   is NAMESPACE-QUALIFIED and whose head-name ∈ `head-names`. Plain `defn`
   (unqualified head) is excluded — only alias-qualified heads like `a/defn`,
   `a/theorem`, `t/ann` match, which is what distinguishes ansatz/typed forms
   from ordinary defs without resolving aliases. Returns #{} on parse failure."
  [source head-names]
  (rescue #{}
    (if (or (not (string? source)) (str/blank? source))
      #{}
      (let [z0 (z/of-string source {:track-position? true})]
        (into #{}
              (keep (fn [loc]
                      (when (= :list (z/tag loc))
                        (let [h (rescue nil (z/sexpr (z/down loc)))]
                          (when (and (symbol? h) (namespace h)
                                     (contains? head-names (name h)))
                            (let [subj (rescue nil (z/sexpr (z/right (z/down loc))))]
                              (when (symbol? subj) (name subj))))))))
              (->> z0 (iterate z/right) (take-while some?)))))))

(defn file-evidence
  "Evidence sets for one source string: which subject-names carry each rung's
   signal. Rung 1 is universal, so is not stored here.

   :typed is the full Rung-3 subject set and drives the rung. :typed-malli is
   its schema-derived subset — subjects annotated via the hive-spi.schema.typed-
   ann macro `ann-op`, whose Typed Clojure type is projected from the SAME
   registered malli schema and is therefore provably consistent with the Rung-2
   contract. The complement is hand-written `t/ann` (best-effort, may drift)."
  [source]
  (let [typed-malli (qualified-head-subjects source #{"ann-op"})
        typed-ann   (qualified-head-subjects source #{"ann"})]
    {:malli       (into #{} (keep :subject) (rescue [] (as/all-schemas source)))
     :typed       (into typed-ann typed-malli)
     :typed-malli typed-malli
     :proof       (qualified-head-subjects source #{"defn" "theorem"})}))

(defn rung-of
  "Highest rung a subject-name reaches given a file's `evidence` map."
  [nm {:keys [malli typed proof]}]
  (cond
    (contains? proof nm) 5
    (contains? typed nm) 3
    (contains? malli nm) 2
    :else                1))

;; ---------------------------------------------------------------------------
;; Scope classification (impure edge: reads carto index + slurps files)
;; ---------------------------------------------------------------------------

(defn- public-defn?
  [{:keys [type visibility]}]
  (and (contains? #{"defn" :defn} type)
       (contains? #{"public" :public} visibility)))

(defn- public-defns
  "Public defn snippets carto has indexed under `scope`: {:qn :file :line …}."
  [scope]
  (->> (rescue [] (cq/carto-search {:ns-pattern "" :code-only? true :scope scope :limit 100000}))
       (filter public-defn?)))

(defn- qn->name [qn]
  (or (some-> (anchor/parse-anchor qn)
              anchor/unqualified-anchor
              anchor/anchor->string)
      (str qn)))

(defn classify-scope
  "Classify every public defn in `scope` by its verify-ladder rung. Slurps
   each file once. Returns vec of {:qn :file :line :rung :evidence}. Rung-3 rows
   also carry :typed-via ∈ {:malli-derived :hand-written} — the provenance of
   the Typed Clojure annotation (schema-projected `ann-op` vs hand-written
   `t/ann`)."
  [scope]
  (let [by-file (group-by :file (public-defns scope))]
    (into []
          (mapcat (fn [[file snippets]]
                    (rescue []
                      (let [ev (file-evidence (slurp file))]
                        (map (fn [{:keys [qn line]}]
                               (let [nm (qn->name qn)
                                     r  (rung-of nm ev)
                                     row {:qn qn :file file :line line
                                          :rung r :evidence (rung->key r)}]
                                 (cond-> row
                                   (= r 3) (assoc :typed-via
                                                  (if (contains? (:typed-malli ev) nm)
                                                    :malli-derived :hand-written)))))
                             snippets)))))
          by-file)))

(defn materialize-form-rows
  "classify-scope's rows as an EAV-shaped, qn-deduped vector — the tabular
   surface the coverage aggregation reads.

   Input:  scope str
   Output: [{:form/qn str :form/file str :form/line int? :form/rung int
             :form/visibility :public}] — one row per DISTINCT :form/qn, last
           occurrence winning, so a qn indexed under several scope-forms is
           counted once.

   Nil-valued attributes are stripped, so :line absent (pre-2026-05-13 indexer
   scopes carry no `line:` tag) yields a row without :form/line rather than one
   with a nil.

   Purely in-memory: no durable store (Datalevin :carto, Datahike :synth,
   Qdrant snippets) is read or written."
  [scope]
  (->> (classify-scope scope)
       (map (fn [{:keys [qn file line rung]}]
              (into {} (remove (comp nil? val))
                    {:form/qn qn :form/file file :form/line line
                     :form/rung rung :form/visibility :public})))
       (reduce (fn [acc row] (assoc acc (:form/qn row) row)) {})
       vals
       vec))

(def coverage-datalog-query
  "The coverage aggregation stated as datalog — group public defns by
   verify-rung. Shipped in `coverage-datalog`'s :query so a caller can run the
   same grouping against a real store; `coverage-datalog` itself computes it
   in-process over `materialize-form-rows`, whose keys this query names."
  '[:find ?rung (count ?e)
    :where
    [?e :form/visibility :public]
    [?e :form/rung ?rung]])

(defn coverage-datalog
  "Verify-ladder coverage for scope — the single source of truth for the
   gradient (coverage delegates here). Dedupes by :form/qn, so counts are
   authoritative even when a qn is indexed under multiple scope-forms.

   :total is derived from the ladder-projected :by-rung (not the raw grouping),
   so :total, :by-rung and :pct can never disagree even if a non-ladder rung
   ever appeared in the data.

   :query carries `coverage-datalog-query` — the datalog statement of what was
   computed, so a caller can run the same aggregation against a real store."
  [scope]
  (let [raw     (->> (materialize-form-rows scope)
                     (filter #(= :public (:form/visibility %)))
                     (group-by :form/rung)
                     (reduce-kv (fn [m rung rows] (assoc m rung (count rows))) {}))
        by-rung (into (sorted-map) (for [{:keys [rung]} ladder] [rung (get raw rung 0)]))
        total   (reduce + 0 (vals by-rung))
        pct     (fn [n] (if (pos? total)
                          (/ (Math/round (* 10000.0 (/ (double n) total))) 100.0)
                          0.0))]
    {:scope   scope
     :total   total
     :by-rung by-rung
     :pct     (into (sorted-map) (for [{:keys [rung]} ladder] [rung (pct (get by-rung rung))]))
     :query   (pr-str coverage-datalog-query)
     :ladder  ladder}))

(defn coverage
  "Verify-ladder coverage gradient for scope — the headline CARTO-VERIFY metric.
   Delegates to coverage-datalog (datalog over an ephemeral form-graph) so the
   number and the query never drift."
  [scope]
  (dissoc (coverage-datalog scope) :query))

;; ---------------------------------------------------------------------------
;; Detector boundary
;; ---------------------------------------------------------------------------

(defn run-fn
  "Detector: public defns below :max-rung (default 2) — the upgrade worklist
   ('boundary fns still at rung <=1'), RANKED BY FAN-IN so high-use boundary
   fns surface first. Fan-in is folded into :confidence = fanin/(fanin+5)
   because the detector handler re-sorts by :confidence DESC; rows are also
   ordered by :fan-in DESC. One batched edge query — never a per-qn loop.
   Note: :fan-in is a union caller-count across scope-forms (good for ranking,
   not an exact caller count)."
  [{:keys [scope max-rung]}]
  (let [scope' (when (string? scope) (not-empty (str/trim scope)))]
    (if-not scope'
      []
      (let [target (or max-rung 2)
            below  (filterv #(< (:rung %) target) (classify-scope scope'))
            qns    (vec (distinct (map :qn below)))
            fan    (if (seq qns)
                     (:qn->caller-cnt
                      (rescue {} (callees/batch-call-edges-by-qn {:qns qns :scope scope'})))
                     {})]
        (->> below
             (map (fn [{:keys [qn file line rung]}]
                    (let [fi (long (get fan qn 0))]
                      {:qn qn :file file :line line :rung rung :fan-in fi
                       :reason (str "verify-rung " rung " (" (rung->label rung)
                                    ") — below target " target "; " fi
                                    " caller(s); add a malli m/=> contract to lift to Rung 2")
                       :confidence (double (/ fi (+ fi 5.0)))})))
             (sort-by (comp - :fan-in))
             vec)))))

(core/register!
 :verify-rung
 {:name        "verify-rung"
  :description (str "Classify public defns by verify-ladder rung "
                    "(1 structural / 2 malli / 3 typed / 5 ansatz-proof) and "
                    "flag those below :max-rung (default 2) — the certainty-"
                    "gradient upgrade worklist.")
  :run-fn      #'run-fn
  :footprint   {:ns-pattern-honored? false
                :form-types          #{"defn"}
                :relations           #{}
                :params-keys         #{:scope :max-rung}
                :tier                :expensive}})