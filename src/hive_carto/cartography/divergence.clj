;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.divergence
  "Does the INDEX still agree with DISK about where each form begins?

   Pure core plus one injected probe, mirroring the probe family in
   `hive-carto.cartography.staleness`. Disk anchors are addressed with
   `digest/form->qn` - the SAME constructor the indexer uses - so a mismatch
   is a real divergence and never a spelling difference."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.digest :as digest]))

(def max-named-divergences
  "Cap on each per-category list a report names. The remainder is counted."
  10)

;; ---------------------------------------------------------------------------
;; Pure core - no I/O
;; ---------------------------------------------------------------------------

(defn indexed-lines
  "Pure. {qn -> line} from `rows`, each {:qn :line}. A row missing either is
   dropped."
  [rows]
  (into {}
        (keep (fn [{:keys [qn line]}]
                (when (and (not (str/blank? (str qn))) (integer? line))
                  [(str qn) (long line)])))
        rows))

(defn outline-lines
  "Pure. {qn -> line} for outline `forms` under `ns-name`, addressed by
   `digest/form->qn`. A form with no :line or a blank :name is dropped."
  [ns-name forms]
  (into {}
        (keep (fn [form]
                (when (and (:line form) (not (str/blank? (str (:name form)))))
                  [(str (digest/form->qn ns-name form)) (long (:line form))])))
        forms))

(defn drifted-lines
  "Pure. Every qn present in BOTH `indexed` and `actual` whose line differs,
   as [{:qn :indexed :actual :delta}], worst-first. Uncapped: this is the
   REPAIR set; `compare-lines` names its head for the report."
  [indexed actual]
  (->> (keys indexed)
       (filter #(contains? actual %))
       (keep (fn [qn]
               (let [i (get indexed qn)
                     a (get actual qn)]
                 (when (not= i a)
                   {:qn qn :indexed i :actual a :delta (- a i)}))))
       (sort-by (fn [m] (- (Math/abs (long (:delta m))))))
       vec))

(defn compare-lines
  "Pure. How `indexed` differs from `actual`, both {qn -> line}.

   Always: `{:checked int :agreed int :diverged? bool}` where :checked counts
   qns present in BOTH and :agreed how many of those carry the same line.
   Additionally, each capped at `max-named-divergences`:
     :drifted   [{:qn :indexed :actual :delta}]  worst-first
     :missing   [qn]  on disk, NO row      (the qn-collision shape)
     :orphaned  [qn]  a row, NOT on disk
   plus :drifted-truncated / :missing-truncated / :orphaned-truncated naming
   how many were withheld from each list (absent when none were).

   `:diverged?` is set by :drifted or :missing ONLY. An orphaned row does not
   make any line untrustworthy, and the category carries benign entries a
   top-level outline can never vouch for - vars a PROJECT macro generated,
   which have a row but no form. It stays in the report as hygiene, and out of
   the boolean a caller gates on.

   The drift list is `drifted-lines`, capped; a repair reads that fn directly."
  [indexed actual]
  (let [common  (filterv #(contains? actual %) (keys indexed))
        drift   (drifted-lines indexed actual)
        missing (vec (sort (remove #(contains? indexed %) (keys actual))))
        orphan  (vec (sort (remove #(contains? actual %) (keys indexed))))
        cap     (fn [xs] (vec (take max-named-divergences xs)))
        held    (fn [xs] (max 0 (- (count xs) max-named-divergences)))]
    (cond-> {:checked   (count common)
             :agreed    (- (count common) (count drift))
             :diverged? (boolean (or (seq drift) (seq missing)))}
      (seq drift)           (assoc :drifted (cap drift))
      (pos? (held drift))   (assoc :drifted-truncated (held drift))
      (seq missing)         (assoc :missing (cap missing))
      (pos? (held missing)) (assoc :missing-truncated (held missing))
      (seq orphan)          (assoc :orphaned (cap orphan))
      (pos? (held orphan))  (assoc :orphaned-truncated (held orphan)))))

(defn authoritative-entries
  "Pure given `tag-of` and `id-fn`. The snippet `entries` whose id IS
   `(id-fn qn project-id)` for their own `qn:` tag, minus any tagged
   `macro-generated`. The entries themselves, untouched, so a caller that must
   WRITE one back (a line-tag repair) has its id and tags in hand;
   `authoritative-rows` is this projected to {:qn :line}."
  [entries tag-of id-fn project-id]
  (into []
        (filter (fn [e]
                  (let [tags (:tags e)
                        qn   (tag-of "qn:" tags)]
                    (and (not (str/blank? (str qn)))
                         (not (contains? (set tags) "macro-generated"))
                         (= (str (id-fn qn project-id)) (str (:id e)))))))
        entries))

(defn authoritative-rows
  "Pure given `tag-of` and `id-fn`. Snippet `entries` -> [{:qn :line}], keeping
   ONLY the row whose id IS `(id-fn qn project-id)`.

   `tag-of` is (fn [prefix tags] -> string|nil); `id-fn` is (fn [qn pid] -> id).
   Entries tagged `macro-generated` are dropped: they have no top-level form on
   disk, so no outline can vouch for them.

   Identity is `(qn, project-id)` under UUID v5, so a qn indexed under a
   NON-canonical project-id spelling (an absolute path rather than the short
   name) mints a different UUID and its row survives alongside the canonical
   one. Selecting by canonical id is a total tie-break that needs no ordering,
   no recency tag and no arrival-order assumption.

   The selection itself is `authoritative-entries`; this is its projection."
  [entries tag-of id-fn project-id]
  (into []
        (map (fn [e]
               (let [tags (:tags e)]
                 {:qn   (tag-of "qn:" tags)
                  :line (some-> (tag-of "line:" tags) parse-long)})))
        (authoritative-entries entries tag-of id-fn project-id)))

;; ---------------------------------------------------------------------------
;; DIP seam
;; ---------------------------------------------------------------------------

(defprotocol DivergenceProbe
  "Seam over the row store and the on-disk outline, so a handler can ask
   whether a file's rows still match disk without binding either collaborator."
  (-divergence [this file]
    "Divergence report for ONE file, or nil when UNKNOWN - no rows, no outline,
     or no resolvable namespace. nil is never 'agreed'."))

(defrecord OutlineDivergenceProbe [rows-fn outline-fn ns-fn]
  DivergenceProbe
  (-divergence [_ file]
    (when (and rows-fn outline-fn ns-fn (not (str/blank? (str file))))
      (let [forms  (:forms (outline-fn {:file file}))
            ns-nm  (ns-fn file)]
        (when (and (seq forms) (not (str/blank? (str ns-nm))))
          (let [indexed (indexed-lines (rows-fn file))]
            (when (seq indexed)
              (assoc (compare-lines indexed (outline-lines ns-nm forms))
                     :file file))))))))

(defn- resolve-var
  "The VAR, not its value, so a reload is seen. nil when absent."
  [sym]
  (try (requiring-resolve sym) (catch Throwable _ nil)))

(defn default-divergence-probe
  "Probe wired to the carto row store and carto's own outline. Any collaborator
   that will not resolve is left nil, which makes `-divergence` answer UNKNOWN.

   `scope` is canonicalized before it keys identity, so the probe selects the
   same row the scanner would have written."
  ([] (default-divergence-probe nil))
  ([scope]
   (let [qm      (resolve-var 'hive-carto.carto-editing.bridges/query-memory)
         tagf    (resolve-var 'hive-carto.carto-editing.bridges/extract-tag)
         outline (resolve-var 'hive-carto.structural/outline)
         ns-of   (resolve-var 'hive-carto.carto-editing.bridges/file-path->ns-name)
         canon   (resolve-var 'hive-carto.cartography.config/canonical-project-id)
         pid     (if canon (canon scope) scope)]
     (->OutlineDivergenceProbe
      (when (and qm tagf)
        (fn [file]
          (authoritative-rows (qm ["carto" (str "file:" file)] scope
                                  :limit 5000
                                  :include-content? false
                                  :output-fields [:id :tags :project-id])
                              tagf
                              digest/generate-entry-id
                              pid)))
      outline
      ns-of))))

(defn divergence
  "Best-effort divergence report for `file`, or nil when unknown / on any
   error. A query must never fail because the probe could not run.
   See `compare-lines` for the report shape."
  ([file] (divergence (default-divergence-probe) file))
  ([probe file] (r/rescue nil (-divergence probe file))))
