;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.path-rewrite
  "Sed-like KG path prefix rewrite.

   Problem
   -------
   KG entries (disc entities, memory entries) carry absolute file paths
   rooted at `$HOME`. When `$HOME` changes — user rename, PC reformat,
   multi-machine sync — the KG silently splits between old and new
   prefixes. Downstream ops (`carto_update_callers_requires`, CartoPatch
   resolution) then fail with `form-not-in-kg`.

   Contract
   --------
   `(rewrite-paths! {:from … :to … :scope … :dry-run? bool})`
   → `{:discs-updated N :entries-updated M :preview [{:old … :new …} …]}`

   Design
   ------
   Pure plan layer (axioms):
     - `rewrite-path-prefix` — string op
     - `plan-disc-rewrite`   — seq of discs  → updates
     - `plan-entry-rewrite`  — seq of entries → updates
   Effectful apply layer (theorems):
     - `apply-disc-updates!`  via hive-mcp.knowledge-graph.disc.crud bridge
     - `apply-entry-updates!` via hive-mcp.vectordb.facade bridge
   Orchestrator (behavior):
     - `rewrite-paths!` — discover + plan + (dry-run? | apply)

   Idempotent: applying the same (from, to) twice yields zero further
   updates because planning filters out entries whose path already
   matches the target prefix.

   Scoped: only entries/discs whose project-id matches `:scope` are
   considered.

   Non-destructive: no retractions — every update is a tag/path rewrite."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.scan.cutoff :as scan-cutoff]))

;; =============================================================================
;; Pure axioms
;; =============================================================================

(def ^:private file-tag-prefix
  "Prefix used on memory-entry tags to encode a file path."
  "file:")

(defn rewrite-path-prefix
  "Return `path` with leading `from` swapped for `to`. Returns nil when
   `path` does not start with `from`.

   Idempotency guard: if `path` already starts with `to`, returns nil so
   callers filter the entry out of the update batch."
  [path from to]
  (cond
    (or (nil? path) (not (string? path))) nil
    (not (string? from))                  nil
    (not (string? to))                    nil
    (str/starts-with? path to)            nil
    (str/starts-with? path from)          (str to (subs path (count from)))
    :else                                 nil))

(defn- file-tag?
  "True when `tag` encodes a file path (prefix 'file:')."
  [tag]
  (and (string? tag) (str/starts-with? tag file-tag-prefix)))

(defn- tag->path
  "Strip the 'file:' prefix from a file-tag, yielding the raw path."
  [tag]
  (subs tag (count file-tag-prefix)))

(defn- path->tag
  "Encode a file path as a 'file:<path>' tag."
  [path]
  (str file-tag-prefix path))

(defn rewrite-file-tag
  "Rewrite a single tag if it encodes a file path under `from`. Returns
   the rewritten tag, or nil when the tag is unchanged (non-file-tag,
   path not under from, or path already at to)."
  [tag from to]
  (when (file-tag? tag)
    (when-let [new-path (rewrite-path-prefix (tag->path tag) from to)]
      (path->tag new-path))))

(defn rewrite-entry-tags
  "Replace any 'file:<from>*' tag on an entry with 'file:<to>*'. Returns
   the new tags vec, or nil when no rewrite is needed."
  [tags from to]
  (let [rewritten (mapv (fn [tag]
                          (or (rewrite-file-tag tag from to) tag))
                        (or tags []))]
    (when (not= rewritten (vec (or tags [])))
      rewritten)))

;; =============================================================================
;; Plan layer (pure over collections)
;; =============================================================================

(defn plan-disc-rewrite
  "Given a seq of disc entities, produce a vec of update plans
   `[{:old-path :new-path :disc-id}]` — one per disc whose
   `:disc/path` needs rewriting."
  [discs from to]
  (into []
        (keep (fn [disc]
                (let [old-path (:disc/path disc)]
                  (when-let [new-path (rewrite-path-prefix old-path from to)]
                    {:old-path old-path
                     :new-path new-path
                     :disc-id  (:db/id disc)}))))
        discs))

(defn plan-entry-rewrite
  "Given a seq of memory entries, produce a vec of update plans
   `[{:id :old-tags :new-tags}]` — one per entry whose tags contain
   a rewritable file-tag."
  [entries from to]
  (into []
        (keep (fn [entry]
                (when-let [new-tags (rewrite-entry-tags (:tags entry) from to)]
                  {:id       (:id entry)
                   :old-tags (:tags entry)
                   :new-tags new-tags})))
        entries))

(defn preview
  "Project a plan into a `[{:kind :old :new}]` vec of path diffs suitable
   for dry-run output. Handles both disc plans and entry plans."
  [disc-plan entry-plan]
  (into []
        (concat
          (map (fn [{:keys [old-path new-path]}]
                 {:kind :disc :old old-path :new new-path})
               disc-plan)
          (mapcat (fn [{:keys [old-tags new-tags]}]
                    (let [old-files (filterv file-tag? old-tags)
                          new-files (filterv file-tag? new-tags)]
                      (for [[o n] (map vector (sort old-files) (sort new-files))
                            :when (not= o n)]
                        {:kind :entry :old (tag->path o) :new (tag->path n)})))
                  entry-plan))))

;; =============================================================================
;; Effectful apply layer (bridges)
;; =============================================================================

(defn- resolve-fn
  "Lazy resolve across the hive-mcp boundary. Returns the var or nil."
  [sym]
  (bridges/try-resolve sym))

(defn- query-all-discs
  "Fetch every disc entity for `scope` via the hive-mcp disc-crud bridge.
   Returns a (possibly empty) seq."
  [scope]
  (if-let [f (resolve-fn 'hive-mcp.knowledge-graph.disc.crud/get-all-discs)]
    (try (f :project-id scope)
         (catch Exception e
           (log/warn "disc bridge query failed:" (ex-message e))
           []))
    []))

(defn- query-all-entries
  "Fetch every memory entry in `scope` via the vectordb facade. The
   facade lacks a prefix-tag filter, so this returns ALL entries for the
   scope — caller filters in `plan-entry-rewrite`."
  [scope limit]
  (if-let [f (resolve-fn 'hive-mcp.vectordb.facade/query-entries)]
    (try (f :project-id scope :limit limit)
         (catch Exception e
           (log/warn "memory bridge query failed:" (ex-message e))
           []))
    []))

(defn- update-entry-tags!
  "Patch `:tags` on a single entry via the vectordb facade."
  [id new-tags]
  (when-let [f (resolve-fn 'hive-mcp.vectordb.facade/update-entry!)]
    (try (f id {:tags new-tags})
         (catch Exception e
           (log/warn "entry update failed for" id ":" (ex-message e))
           nil))))

(defn- update-disc-path!
  "Patch `:disc/path` on a single disc via the hive-mcp disc-crud bridge."
  [old-path new-path]
  (when-let [f (resolve-fn 'hive-mcp.knowledge-graph.disc.crud/update-disc!)]
    (try (f old-path {:disc/path new-path})
         (catch Exception e
           (log/warn "disc update failed for" old-path ":" (ex-message e))
           nil))))

(defn- apply-disc-updates!
  "Transact every disc update. Returns the count applied."
  [plan]
  (reduce (fn [n {:keys [old-path new-path]}]
            (if (update-disc-path! old-path new-path)
              (inc n) n))
          0
          plan))

(defn- apply-entry-updates!
  "Transact every memory-entry tag rewrite. Returns the count applied."
  [plan]
  (reduce (fn [n {:keys [id new-tags]}]
            (if (update-entry-tags! id new-tags)
              (inc n) n))
          0
          plan))

;; =============================================================================
;; Orchestrator (behavior)
;; =============================================================================

(defn- forget-rekeyed!
  "Drop the early-cutoff checkpoints of every path a rewrite re-keys, old
   and new (`scan.cutoff/forget-files!`): the rows now name another path, so
   neither may be cut off against the projection recorded before. Returns the
   count of paths dropped."
  [diff]
  (let [paths (distinct (mapcat (juxt :old :new) diff))]
    (scan-cutoff/forget-files! paths)
    (count paths)))

(defn- validate-args
  "Return nil when args are well-formed, else an {:error …} map."
  [{:keys [from to scope]}]
  (cond
    (or (nil? from) (not (string? from)) (str/blank? from))
    {:error "Provide :from — non-blank prefix string"}

    (or (nil? to)   (not (string? to))   (str/blank? to))
    {:error "Provide :to — non-blank prefix string"}

    (= from to)
    {:error "Provide distinct :from and :to prefixes (no-op otherwise)"}

    (or (nil? scope) (not (string? scope)) (str/blank? scope))
    {:error "Provide :scope — project-id string"}

    :else nil))

(defn rewrite-paths!
  "Rewrite every KG file-path of `:from` → `:to` within `:scope`.

   Params:
     :from      — old absolute-path prefix (e.g. \"/home/alice\")
     :to        — new absolute-path prefix (e.g. \"/home/charlie\")
     :scope     — project-id string
     :dry-run?  — when true, return the plan without transacting
     :entry-limit — max memory entries to scan (default 10000)

   Returns:
     {:ok true
      :discs-updated   N
      :entries-updated M
      :preview         [{:kind :disc|:entry :old p :new p} …]}
     or {:error str}."
  [{:keys [from to scope dry-run? entry-limit]
    :or   {entry-limit 10000}
    :as   opts}]
  (or (validate-args opts)
      (let [discs       (query-all-discs scope)
            entries     (query-all-entries scope entry-limit)
            disc-plan   (plan-disc-rewrite discs from to)
            entry-plan  (plan-entry-rewrite entries from to)
            diff        (preview disc-plan entry-plan)]
        (log/info "rewrite-paths!" {:scope scope :from from :to to
                                    :dry-run? dry-run?
                                    :candidate-discs (count disc-plan)
                                    :candidate-entries (count entry-plan)})
        (if dry-run?
          {:ok              true
           :dry-run?        true
           :discs-updated   0
           :entries-updated 0
           :preview         diff
           :candidates      {:discs (count disc-plan)
                             :entries (count entry-plan)}}
          {:ok              true
           :dry-run?        false
           :forgotten       (forget-rekeyed! diff)
           :discs-updated   (apply-disc-updates! disc-plan)
           :entries-updated (apply-entry-updates! entry-plan)
           :preview         diff}))))
