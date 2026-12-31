;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.contract-density
  "MCP handler for the contract-density abstention map.

   Thin facade over `hive-carto.candidate.contract-density/abstention-map`:
   resolves the scope's index roots, wires the KG caller-count layer, caps
   the queue, and shapes the MCP payload."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.read :as carto-read]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.scope-catalog :as catalog]
            [hive-carto.candidate.contract-density :as density]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-bool coerce-int]]
            [hive-carto.cartography.search-paths :as search-paths]
            [malli.core :as m]
            [clojure.java.io :as io]
            [hive-carto.candidate.mallify.static.provider :as static]))

(def ^:private default-limit 20)

(defn- explicit-dirs
  "Non-blank string entries of `paths`, or nil when none."
  [paths]
  (when (sequential? paths)
    (not-empty
     (into [] (comp (filter string?) (remove str/blank?)) paths))))

(defn- callers-off?
  "True when `with-callers?` explicitly disables the KG caller layer."
  [with-callers?]
  (or (false? with-callers?) (= "false" with-callers?)))

(defn- inferable-on?
  "True when `with-inferable?` explicitly enables the static inference layer.

   Opt-in, not default: the sweep infers every root before answering, which is
   a batch cost on a large scope. Left off, the layer reads as UNOBSERVED,
   which is what it has always been — never as 'nothing is inferable'."
  [with-inferable?]
  (or (true? with-inferable?) (= "true" with-inferable?)))

(defn kg-caller-count-fn
  "qn -> caller count over the carto KG for `scope`; nil unless the KG read
   positively succeeded — an unobserved layer, never a zero.

   ONE KG round trip per qn: kept for single-qn callers. The density scan uses
   `kg-caller-counts-fn`, which answers a whole batch in one edge read."
  [scope]
  (fn [qn]
    (let [rows (carto-read/carto-callers {:qn qn :scope scope})]
      (when (some-> (cerr/result-of rows) cerr/ok?)
        (count rows)))))

(defn caller-counts-of
  "Pure: {qn count} for `qns` from the scope naming map `id->info`
   ({id {:qn ..}}) and the incoming edges `by-id` ({id [edge]}) of every id of
   those qns. Counted as `carto-callers` counts rows: :depends-on edges, one per
   call site (`dedup-edges`), minus self-loops between ids of the same qn. A qn
   the map does not name is ABSENT (unobserved), never zero."
  [qns id->info by-id]
  (let [qn-set  (set qns)
        ;; A row the catalog answered WITHOUT an id names no node whose edges
        ;; could be read: skipped, so its qn stays absent (unobserved), never 0.
        qn->ids (reduce-kv (fn [acc id {:keys [qn]}]
                             (if (and (some? id) (contains? qn-set qn))
                               (update acc qn (fnil conj []) id)
                               acc))
                           {} id->info)]
    (into {}
          (map (fn [[qn ids]]
                 [qn (count (edges/surviving-neighbor-refs
                             (edges/dedup-edges (or (edges/union-edges by-id ids) []))
                             {:relation :depends-on
                              :neighbor-key :kg-edge/from
                              :id-set (set ids)}))]))
          qn->ids)))

(defn kg-caller-counts-fn
  "The BATCH caller-count port for `scope`: qns -> {qn count}, nil when the
   KG could not be read. One batch costs the scope's cached naming map
   (`scope-catalog`) plus ONE incoming-edge read over every id of the batch,
   under one budgeted gate hold, instead of a resolve + edge read per qn."
  [scope]
  (fn [qns]
    (resolve/run-budgeted
     :contract-density-callers
     (fn []
       (when-let [info (catalog/scope-info (:scopes (resolve/resolve-scope scope)))]
         (let [qn-set (set qns)
               ids    (into [] (comp (filter (fn [[id {:keys [qn]}]]
                                               (and (some? id) (contains? qn-set qn))))
                                     (map key))
                            info)]
           (if (empty? ids)
             {}
             (when-let [by-id (edges/batch-get-edges-to ids scope)]
               (caller-counts-of qns info by-id))))))
     nil)))

(def default-budget-ms
  "Elapsed budget of the SOURCE scan when the caller names none: half the
   bridge's 60 s default, so the caller batch and the answer still fit."
  30000)

(defn density-request
  "abstention-map args for MCP `params`, or nil when no ON-DISK directory
   resolves — a guessed-but-absent root is a refusal, never an empty scan.
   Explicit :paths win over scope resolution. Scope scans default to deps.edn
   :paths only; :include-extra-paths? true opts into alias :extra-paths and the
   wider Carto index roots. :limit caps the returned queue (default 20);
   :with-callers? false wires no caller layer (unobserved) instead of the
   batched KG port; :with-inferable? true wires the static inference layer,
   which populates :density/inferable? instead of leaving it unobserved.
   :max-files and :budget-ms bound the source scan (budget default
   `default-budget-ms`; 0 lifts it); past either the answer is partial."
  [{:keys [scope limit with-callers? with-inferable? paths include-extra-paths?
           max-files budget-ms]}]
  (let [dirs (->> (or (explicit-dirs paths)
                      ((if (true? (coerce-bool include-extra-paths?))
                         search-paths/scope->search-paths
                         search-paths/scope->base-search-paths)
                       scope))
                  ;; A Clojure FILE is a root too: a partial answer's :next names
                  ;; single files when only part of a directory is left.
                  (filter #(let [f (io/file %)]
                             (or (.isDirectory f) (density/clj-file? f))))
                  vec)
        budget (coerce-int budget-ms)]
    (when (seq dirs)
      (cond-> {:dirs dirs
               :limit (or (coerce-int limit) default-limit)
               :max-files (coerce-int max-files)
               :budget-ms (if (some? budget) budget default-budget-ms)}
        ;; The batch port reads the SCOPE's naming map; with no scope there is
        ;; none to read, so it would mark every row unobserved. Fall back to the
        ;; per-qn port, which resolves a scopeless qn globally, as staging did.
        (and (not (callers-off? with-callers?)) (str/blank? scope))
        (assoc :caller-count-fn (kg-caller-count-fn scope))
        (and (not (callers-off? with-callers?)) (not (str/blank? scope)))
        (assoc :caller-counts-fn (kg-caller-counts-fn scope))
        (inferable-on? with-inferable?)
        (assoc :inferable-fn (static/inferable-fn dirs))))))

(defn continuation
  "The exact MCP call that scans what a partial answer left out: the same
   params over `remaining-paths`, or nil when the answer is complete."
  [command params result]
  (when-let [paths (seq (get-in result [:density/coverage :remaining-paths]))]
    (merge {:command command}
           (select-keys params [:scope :limit :with-callers? :with-inferable?
                                :budget-ms :max-files :top :strategy :evidence])
           {:paths (vec paths)})))

(defn density-payload
  "The contract-density result map for MCP `params`, or nil when no directory
   resolves: command echo + scope provenance + `abstention-map` output. A
   partial answer (scan budget reached) carries :next, the call completing it."
  [{:keys [scope paths with-callers? with-inferable?] :as params}]
  (when-let [request (density-request params)]
    (let [result (density/abstention-map request)]
      (cond-> (merge {:command "contract-density"
                      :scope scope
                      :scope-source (cond
                                      (explicit-dirs paths) "paths"
                                      (and (string? scope)
                                           (not (str/blank? scope))) "scope"
                                      :else "derived-from-cwd")
                      :dirs (:dirs request)
                      :limit (:limit request)
                      :budget-ms (:budget-ms request)
                      :callers-observed? (not (callers-off? with-callers?))
                      :inferable-observed? (inferable-on? with-inferable?)}
                     result)
        (:density/caller-lookups-failed result)
        (assoc :callers-note
               (str (:density/caller-lookups-failed result) " of "
                    (:density/caller-lookups result)
                    " caller-count batches could not be read (KG busy or over its "
                    "budget); those rows are unobserved, not zero. Narrow paths, or "
                    "pass with-callers? false for a source-only ranking."))
        (:density/partial? result)
        (assoc :next (continuation "contract-density" params result)
               :partial-note (str "partial: scanned "
                                  (get-in result [:density/coverage :files-scanned]) " of "
                                  (get-in result [:density/coverage :files-total])
                                  " files before " (name (get-in result [:density/coverage :stopped-by]))
                                  "; run :next for the rest, or narrow paths"))))))

(defn handle-contract-density
  "The abstention map for a scope: density summary + uncontracted forms
   ranked by blocking score (1 + caller-count), queue capped by :limit.
   Params: scope | paths, include-extra-paths? (default false), limit (default
   20), with-callers? (default true), with-inferable? (default false)."
  [{:keys [scope] :as params}]
  (if-let [payload (density-payload params)]
    (text-result payload)
    (error-result
     (str "contract-density: unresolvable scope - pass scope "
          "(project-id or abs path) or paths; got scope=" (pr-str scope)))))

(m/=> kg-caller-count-fn [:=> [:cat [:maybe :string]] ifn?])
(m/=> density-request [:=> [:cat :map] [:maybe :map]])
(m/=> density-payload [:=> [:cat :map] [:maybe :map]])
