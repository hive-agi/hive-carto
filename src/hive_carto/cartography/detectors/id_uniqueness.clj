;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.id-uniqueness
  "Carto-store identity-uniqueness detector — flags qn-tagged carto
   entries whose canonical id appears more than once in qdrant.

   Why this detector exists
   ------------------------
   Identity is `(qn, scope)`; carto-snippet UUIDs are deterministic via
   `hive-carto.cartography.identity/canonical-id`. Re-scans must
   upsert in place, never mint a fresh UUID. Pre 2026-05-03 they did
   exactly that and the carto store accumulated 39× duplicate entries
   per qn before being root-caused.

   This detector is the durable enforcement: any duplicate `(qn, scope)`
   pair surfaces as a high-confidence finding so the regression cannot
   silently re-grow.

   Algorithm
   ---------
   1. Pull all carto entries in `:scope` via carto-facade/query-entries.
   2. Filter to qn-tagged entries (file-hash entries have a separate
      identity domain via `store-hashes!*`).
   3. Group by `(qn, scope)`.
   4. Emit a finding for any group with `count > 1`.

   Confidence scoring
   ------------------
     1.0 — duplicate count > 1 (factual; not a heuristic)

   Output shape (per `core/register!` contract — 5 mandatory keys + 3 extras):
     {:qn :file :line :reason :confidence
      :duplicate-count :ids :canonical-id}

   `:ids` is a vec of all qdrant point-ids holding this `(qn, scope)`,
   `:canonical-id` is the deterministic id every entry SHOULD live
   under. Remediation is wipe-and-rescan:
   `hive-carto.cartography.purge/purge-scope!` drops the scope's carto
   entries, then `hive-carto.cartography.scan/scan-project!` repopulates
   them under their canonical ids."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.scope :as cscope]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private fetch-limit
  "Hard cap on carto-facade query batch — large enough for hive-knowledge
   (~130k entries) without falling off a paging cliff."
  200000)

;; =============================================================================
;; Lazy fn resolution (no compile-time coupling)
;; =============================================================================

(defn- resolve-fn [sym]
  (r/rescue nil (requiring-resolve sym)))

(defn fetch-entries
  "Pull qn-tagged carto entries for `scope` from the carto-facade. Returns
   `[]` when the facade ns isn't loadable (e.g. test environments where
   hive-mcp's vectordb is absent). Held in its own var so tests can
   `with-redefs` it without coupling to the foreign ns."
  [scope]
  (if-let [query-fn (resolve-fn 'hive-carto.cartography.vectordb-facade/query-entries)]
    (rescue []
      ;; alias-set bucket, not the raw scope — a path-form scope must pull the
      ;; same project's entries as the project-id form (kanban 20260615025625).
      (query-fn :tags ["carto"]
                :project-ids (:scopes (cscope/resolve-scope scope))
                :limit fetch-limit))
    []))

;; =============================================================================
;; Tag introspection
;; =============================================================================

(def ^:private qn-tag-prefix    "qn:")
(def ^:private scope-tag-prefix "scope:project:")

(defn- tag-with-prefix [tags prefix]
  (some (fn [t]
          (when (and (string? t) (str/starts-with? t prefix))
            (subs t (count prefix))))
        tags))

(defn- entry->identity
  "Returns [qn scope] when the entry carries a qn-tag, else nil."
  [entry]
  (when-let [qn (tag-with-prefix (:tags entry) qn-tag-prefix)]
    [qn (or (tag-with-prefix (:tags entry) scope-tag-prefix) "")]))

;; =============================================================================
;; Run
;; =============================================================================

(defn- group->finding
  "Build a finding row for a (qn, scope) group with > 1 entries."
  [[[qn scope] entries]]
  {:qn               qn
   :file             nil
   :line             nil
   :reason           (str "Duplicate carto entry — " (count entries)
                          " qdrant points hold (qn=" qn " scope=" scope ").")
   :confidence       1.0
   :duplicate-count  (count entries)
   :canonical-id     (cid/canonical-id qn scope)
   :ids              (mapv :id entries)})

(defn run-fn
  "Detector run-fn. Pulls carto entries, groups by (qn, scope), emits a
   finding per duplicate group. Returns [] on empty scope or unavailable
   carto-facade."
  [{:keys [scope]}]
  (let [entries (fetch-entries scope)
        groups  (->> entries
                     (keep #(when-let [k (entry->identity %)]
                              [k %]))
                     (group-by first)
                     (map (fn [[k pairs]] [k (mapv second pairs)])))
        dupes   (filter (fn [[_k es]] (> (count es) 1)) groups)]
    (mapv group->finding dupes)))

;; =============================================================================
;; Registration
;; =============================================================================

(core/register!
  :id-uniqueness
  {:name        "id-uniqueness"
   :description (str "Flag carto qdrant entries that violate the "
                     "(qn, scope)-uniqueness invariant. Identity is "
                     "deterministic via cartography.identity/canonical-id; "
                     "any group of > 1 qdrant points sharing a (qn, scope) "
                     "tag pair is a regression of the random-id bug fixed "
                     "2026-05-03 and orphans KG edges. Confidence is fixed "
                     "1.0 — this detector reports facts, not heuristics.")
   :run-fn      #'run-fn
   :footprint   {:ns-pattern-honored? false
                 :form-types          #{"defn" "def"}
                 :relations           #{}
                 :params-keys         #{:scope}}})
