;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.bridges
  "Shared KG / memory / event adapter layer for carto-editing.

   All cross-module dependencies are resolved lazily via requiring-resolve
   so this namespace has zero compile-time coupling to hive-mcp internals.

   Extracted from interceptors.clj and propagation.clj to deduplicate
   identical bridge functions that were copy-pasted across both files."
  (:require [hive-carto.resolve :as lazy]
            [hive-carto.cartography.entry-query :as eq]
            [clojure.string :as str]
            [hive-spi.log.ports :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.cartography.scan.tags :as scan-tags]
            [hive-shape.fs.source-exts :as ext])
  (:import [java.security MessageDigest]))

;; =============================================================================
;; Symbol Resolution (lazy -- no compile-time coupling)
;; =============================================================================

(def try-resolve
  "Re-export of `hive-carto.resolve/try-resolve`. Stays a var: callers rebind
   this name with with-redefs."
  #'lazy/try-resolve)

(defn scope-bucket
  "Scope -> vec of every project-id spelling to query: the raw scope, its
   canonical project-id and the stored alias-set bucket (host scope resolver,
   when present). A snippet answers only to the spelling it was indexed
   under, so a single-spelling query silently drops entries indexed under an
   equivalent scope. Cold/leaf fallback:
   [scope]. nil -> [nil] (cross-project, no filter)."
  [scope]
  (if (nil? scope)
    [nil]
    (let [rs (try-resolve 'hive-carto.cartography.scope/resolve-scope)
          {:keys [pid scopes]} (when rs (try (rs scope) (catch Exception _ nil)))]
      (vec (distinct (concat [scope] (when pid [pid]) scopes))))))

;; =============================================================================
;; Content Hashing (SHA-256)
;; =============================================================================

(defn sha256
  "Compute SHA-256 hex digest of a string. Pure."
  ^String [^String s]
  (let [digest (MessageDigest/getInstance "SHA-256")
        bytes  (.digest digest (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" %) bytes))))

(defn file-content-hash
  "Compute SHA-256 hash of a file's content. Returns hex string or nil."
  [file-path]
  (rescue nil
    (sha256 (slurp file-path))))

;; =============================================================================
;; Tag Helpers
;; =============================================================================

(defn extract-tag
  "Extract value from a prefixed tag, e.g. (extract-tag \"ns:\" tags) -> \"some.ns\"

   Re-export of `scan.tags/extract-tag`; must remain a var."
  [prefix tags]
  (scan-tags/extract-tag prefix tags))

(def ^:private default-source-root-markers
  "Delimited source-root segments stripped to derive a namespace from a path.
   Each is matched whole (leading + trailing slash) so the remainder never
   keeps a leading separator (the .captioning.* leading-dot bug)."
  ["/src/" "/test-int/" "/test/" "/dev/" "/resources/"])

(defn source-root-markers
  "Delimited source-root segments (\"/<root>/\") used to strip a source root off
   a file path.

   Arity 0 -> the static defaults (src, test-int, test, dev, resources).
   Arity 1 -> those defaults followed by every root
   `hive-shape.fs.ops/discover-source-roots` reports for `project-dir`:
   deps.edn `:paths` plus every alias `:extra-paths`, the `.hive-project.edn`
   `:carto :source-roots` walk-up chain, and the on-disk src/test/dev
   fallback. Deduped, never throws."
  ([] default-source-root-markers)
  ([project-dir]
   (into default-source-root-markers
         (comp (filter string?)
               (map #(str "/" (str/replace % #"^/+|/+$" "") "/"))
               (remove (set default-source-root-markers))
               (distinct))
         (rescue nil (file-ops/discover-source-roots project-dir)))))

(defn project-dir-of
  "Nearest ancestor directory of `file-path` holding a deps.edn or
   .hive-project.edn manifest, as a canonical path string, or nil. Never
   throws. The walk starts at the file's parent, even when `file-path` names
   a directory. The one walk-up carto uses to find a file's project (worker
   JVMs included), delegated to `hive-shape.fs.roots/project-dir-of`."
  [file-path]
  (rescue nil
    (file-ops/project-dir-of
     (.getParent (.getCanonicalFile (java.io.File. ^String file-path))))))

(defn- strip-syntax-ext
  "`s` without its trailing Clojure-syntax extension, from the registry set.
   Longest match first, so .cljrs is not mistaken for .cljr."
  [s]
  (if-let [e (->> ext/clojure-syntax-exts
                  (sort-by (comp - count))
                  (some (fn [e] (when (str/ends-with? s e) e))))]
    (subs s 0 (- (count s) (count e)))
    s))

(defn- ns-from-markers
  "Namespace name for `file-path` after stripping the EARLIEST `markers` hit
   and its full delimiter; a tie on start index goes to the LONGEST marker.
   nil when no marker matches.

   The extension comes off via `ext/clojure-syntax-exts`, the registry's own
   set, so every dialect is stripped. A `#\"\\.clj[cs]?$\" literal here left
   .cljd/.cljel/.cljr/.cljrs/.cljw/.lpy/.bb glued on, yielding a well-formed
   namespace symbol that names nothing."
  [file-path markers]
  (let [hit      (->> markers
                      (keep (fn [m]
                              (when-let [i (str/index-of file-path m)]
                                [i (+ i (count m))])))
                      (sort-by (juxt first (comp - second)))
                      first)
        relative (when hit (subs file-path (second hit)))]
    (when relative
      (-> (strip-syntax-ext relative)
          (str/replace "/" ".")
          (str/replace "_" "-")))))

(defn file-path->ns-name
  "Derive namespace name from a Clojure source file path.
   /some/path/src/foo/bar/baz.clj -> foo.bar.baz

   Strips the EARLIEST source-root marker and its full delimiter, so test/dev
   paths don't leak a leading dot; a start-index tie goes to the LONGEST marker.

   Arity 1 tries the default roots first and, only on a miss, the roots
   discovered for the file's own project (nearest ancestor holding deps.edn or
   .hive-project.edn) — so a file under a declared `:carto :source-roots` entry
   such as proofs/ or dev-typed/ still derives its ns. Arity 2 skips the
   walk-up and uses `project-dir` directly.

   nil when no root matches or `file-path` is not a string."
  ([file-path]
   (when (string? file-path)
     (or (ns-from-markers file-path (source-root-markers))
         (when-let [pd (project-dir-of file-path)]
           (ns-from-markers file-path (source-root-markers pd))))))
  ([file-path project-dir]
   (when (string? file-path)
     (ns-from-markers file-path (source-root-markers project-dir)))))

;; =============================================================================
;; Memory / KG Bridges (requiring-resolve, addon boundary)
;; =============================================================================

(defn query-memory
  "Query memory entries by tags via the vectordb facade (Milvus backend).
   `project-id` is expanded to its scope-bucket (raw spelling + canonical
   project-id + stored aliases) so entries indexed under any equivalent
   scope spelling match. Returns vector of entry maps or empty vec.

   Options: `:limit` (200 default), `:include-content?` (true default) and
   `:output-fields` (entry-key names to read; nil = the store's default
   payload)."
  [tags project-id & {:keys [limit include-content? output-fields]
                      :or {limit 200 include-content? true}}]
  ;; Resolves the facade through THIS ns's own `try-resolve` and injects it,
  ;; so callers that stub the seam here still intercept the query.
  (eq/query-entries tags (cond-> {:scopes           (scope-bucket project-id)
                                  :limit            limit
                                  :include-content? include-content?
                                  :on-error         :empty
                                  :query-fn         (try-resolve eq/facade-sym)}
                           (seq output-fields) (assoc :output-fields (vec output-fields)))))

(defn get-entry
  "Retrieve a memory entry by ID via the vectordb facade. Returns entry map or nil."
  [id]
  (when-let [f (try-resolve 'hive-carto.cartography.vectordb-facade/get-entry-by-id)]
    (rescue nil
      (f id))))

(defn get-edges-from
  "Query outgoing KG edges for a node — :carto slot first, legacy default
   store fallback (read.edge-helpers). Returns seq of edge maps or nil."
  [node-id]
  (when-let [f (try-resolve 'hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-from)]
    (rescue nil
      (get (f [node-id]) node-id))))

(defn get-edges-to
  "Query incoming KG edges for a node — :carto slot first, legacy default
   store fallback (read.edge-helpers). Returns seq of edge maps or nil."
  [node-id]
  (when-let [f (try-resolve 'hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-to)]
    (rescue nil
      (get (f [node-id]) node-id))))

(defn batch-get-edges-from
  "Batch query outgoing edges for many node IDs — :carto slot first, legacy
   default store fallback (read.edge-helpers). Returns {node-id -> [edges]}."
  [node-ids]
  (let [ids (seq node-ids)]
    (cond
      (nil? ids) {}
      :else
      (if-let [f (try-resolve 'hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-from)]
        (rescue {}
          (or (f (vec ids)) {}))
        (into {} (map (fn [id] [id (or (get-edges-from id) [])])) ids)))))

(defn batch-get-edges-to
  "Batch query incoming edges for many node IDs — :carto slot first, legacy
   default store fallback (read.edge-helpers). Returns {node-id -> [edges]}."
  [node-ids]
  (let [ids (seq node-ids)]
    (cond
      (nil? ids) {}
      :else
      (if-let [f (try-resolve 'hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-to)]
        (rescue {}
          (or (f (vec ids)) {}))
        (into {} (map (fn [id] [id (or (get-edges-to id) [])])) ids)))))

(defn applies-to-rows
  "Memory-KG :applies-to edges whose :kg-edge/to is one of `targets` (exact
   strings), as #{[from to] ...}. Reads the :default slot, where memory
   edges live (carto's own edges are in :carto). nil when no store is
   installed or the query fails: a missing join degrades to no memories,
   never to an error on the read path."
  [targets]
  (when-let [ts (seq (distinct (filter string? targets)))]
    (when-let [q (try-resolve 'hive-carto.cartography.slots/query)]
      (rescue nil
        (q :default
           '[:find ?from ?to
             :in $ [?to ...]
             :where
             [?e :kg-edge/to ?to]
             [?e :kg-edge/relation :applies-to]
             [?e :kg-edge/from ?from]]
           [(vec ts)])))))

(defn dispatch-event!
  "Fire-and-forget dispatch of an event vector via the event system.
   No-ops when event system is unavailable."
  [event]
  (when-let [dispatch (try-resolve 'hive.events/dispatch-sync)]
    (try
      (dispatch event)
      (catch Exception e
        (log/debug "carto bridge: dispatch failed:" (ex-message e))))))