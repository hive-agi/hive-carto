;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.path-anchor
  "Stored `file:` tags are RELATIVE to an anchor resolved at runtime; absolute
   paths exist only at the boundary that opens a file.

   The anchor of a row is the root of the project its `:project-id` names, as
   this host resolves it (`config/scope->project-dir`: worktree, project tree,
   index, fallback). Nothing machine-specific is written: a row indexed on one
   host reads back correctly on another whose checkout lives elsewhere.

   Pure layer: `relativize`, `absolutize`, `reanchor`, `encode-tags`,
   `decode-tags`, `encode-entry`, `decode-entry`, `query-tag-variants`. Every
   filesystem question is asked through an injected `exists?` fn, and every
   root through the `IPathAnchor` port, so the codec is testable with stubs.

   Decoding a legacy ABSOLUTE tag:
     under the anchor root          -> kept
     outside it, present on disk    -> kept (a file in another checkout)
     outside it, absent             -> re-anchored onto the root when the path
                                       contains the root's directory name and
                                       the re-anchored file exists
     none of the above              -> marked with `unanchored-tag`; read
                                       projections drop such rows.

   The marker is never persisted: `encode-tags` strips it."
  (:require [clojure.string :as str]
            [hive-carto.resolve :as lazy]
            [hive-carto.cartography.worktree :as wt]))

(def file-prefix "file:")

(def unanchored-tag
  "In-memory marker on a decoded row whose stored path names no file on this
   host. Stripped on every write."
  "path:unanchored")

;; =============================================================================
;; Port
;; =============================================================================

(defprotocol IPathAnchor
  (-root [this project-id]
    "Absolute root directory of `project-id` on this host, or nil.")
  (-exists? [this path]
    "True when `path` names an existing file on this host."))

(def ^:private ^:dynamic *resolving?*
  "True while a root is being resolved: resolution may read the index, whose
   rows would ask for a root again."
  false)

(defn- default-root
  [project-id]
  (when (and (not *resolving?*)
             (string? project-id) (not (str/blank? project-id)))
    (when-let [f (lazy/try-resolve 'hive-carto.cartography.config/scope->project-dir)]
      (binding [*resolving?* true]
        (try
          (let [dir (f project-id)]
            (when (and (string? dir) (.isDirectory (java.io.File. ^String dir)))
              dir))
          (catch Throwable _ nil))))))

(def host-anchor
  "The live anchor: project roots via config, existence via java.io.File."
  (reify IPathAnchor
    (-root [_ project-id] (default-root project-id))
    (-exists? [_ path]
      (boolean (and (string? path) (.isFile (java.io.File. ^String path)))))))

(def ^:dynamic *anchor*
  "The anchor the facade codec uses. Rebound by tests to a stub."
  host-anchor)

(defn memo-anchor
  "Wrap `anchor` so each project-id's root is resolved once. Root resolution
   may walk the project tree; a batch read must not repeat it per row."
  [anchor]
  (let [roots (atom {})]
    (reify IPathAnchor
      (-root [_ pid]
        (if (contains? @roots pid)
          (get @roots pid)
          (let [r (-root anchor pid)] (swap! roots assoc pid r) r)))
      (-exists? [_ p] (-exists? anchor p)))))

;; =============================================================================
;; Pure path algebra
;; =============================================================================

(defn absolute? [p] (and (string? p) (str/starts-with? p "/")))

(defn- trim-slash [root] (str/replace root #"/+$" ""))

(defn relativize
  "`path` relative to `root`, or nil when it does not lie under it."
  [root path]
  (when (and (absolute? root) (absolute? path))
    (let [r (str (trim-slash root) "/")]
      (when (and (str/starts-with? path r) (> (count path) (count r)))
        (subs path (count r))))))

(defn absolutize
  "`rel` joined onto `root`. An absolute `rel` is returned unchanged."
  [root rel]
  (cond
    (not (string? rel)) rel
    (absolute? rel)     rel
    (absolute? root)    (str (trim-slash root) "/" rel)
    :else               rel))

(defn reanchor
  "Move a foreign absolute `path` onto `root`: the part after the LAST segment
   equal to root's directory name, joined onto root, when that file exists.
   nil otherwise. `/a/b/proj/src/x.clj` under root `/c/proj` -> `/c/proj/src/x.clj`."
  [root path exists?]
  (when (and (absolute? root) (absolute? path))
    (let [base  (last (str/split (trim-slash root) #"/"))
          parts (str/split path #"/")
          idx   (when base (.lastIndexOf ^java.util.List parts base))]
      (when (and idx (>= idx 0) (< (inc idx) (count parts)))
        (let [cand (absolutize root (str/join "/" (subvec parts (inc idx))))]
          (when (exists? cand) cand))))))

;; =============================================================================
;; Tag codec
;; =============================================================================

(defn file-tag? [t] (and (string? t) (str/starts-with? t file-prefix)))
(defn- tag-path [t] (subs t (count file-prefix)))

(defn encode-tags
  "Tags as they are STORED: a `file:` tag under `root` becomes relative, the
   unanchored marker is dropped. Other tags, and paths outside root, unchanged."
  [root tags]
  (when tags
    (into []
          (comp (remove #{unanchored-tag})
                (map (fn [t]
                       (if (file-tag? t)
                         (if-let [rel (relativize root (tag-path t))]
                           (str file-prefix rel)
                           t)
                         t))))
          tags)))

(defn decode-tags
  "Tags as callers SEE them: relative `file:` tags joined onto `root`; legacy
   absolute tags kept (under root, or present on disk), re-anchored, or marked
   unanchored (see ns doc). With no root, an absolute path is kept only when
   the file exists here."
  [root exists? tags]
  (when tags
    (let [unanchored? (volatile! false)
          out (into []
                    (map (fn [t]
                           (if-not (file-tag? t)
                             t
                             (let [p (tag-path t)]
                               (cond
                                 (not (absolute? p))
                                 (if (absolute? root)
                                   (str file-prefix (absolutize root p))
                                   (do (vreset! unanchored? true) t))

                                 (or (relativize root p) (exists? p))
                                 t

                                 :else
                                 (if-let [moved (reanchor root p exists?)]
                                   (str file-prefix moved)
                                   (do (vreset! unanchored? true) t)))))))
                    tags)]
      (cond-> out
        (and @unanchored? (not (some #{unanchored-tag} out))) (conj unanchored-tag)))))

(defn unanchored?
  "True when a decoded entry (or its tag seq) names no file on this host."
  [entry-or-tags]
  (let [tags (if (map? entry-or-tags) (:tags entry-or-tags) entry-or-tags)]
    (boolean (some #{unanchored-tag} tags))))

;; =============================================================================
;; Entry codec (port-driven)
;; =============================================================================

(defn encode-entry
  "Entry ready to store under `anchor`: tags relative to its project's root."
  ([entry] (encode-entry *anchor* entry))
  ([anchor entry]
   (if (and (map? entry) (seq (:tags entry)))
     (let [root (-root anchor (:project-id entry))]
       (assoc entry :tags (encode-tags root (:tags entry))))
     entry)))

(defn decode-entry
  "Stored entry as callers see it. `fallback-pid` anchors a row that carries
   no `:project-id` of its own (a single-scope query's scope)."
  ([entry] (decode-entry *anchor* nil entry))
  ([anchor fallback-pid entry]
   (if (and (map? entry) (some file-tag? (:tags entry)))
     (let [root (-root anchor (or (:project-id entry) fallback-pid))]
       (assoc entry :tags (decode-tags root #(-exists? anchor %) (:tags entry))))
     entry)))

(defn decode-result
  "Decode a facade answer: a seq of entries, a single entry, or a
   `{:results [...]}` envelope. Anything else passes through."
  [anchor fallback-pid res]
  (let [dec #(decode-entry anchor fallback-pid %)]
    (cond
      (map? res)        (if (sequential? (:results res))
                          (update res :results #(mapv dec %))
                          (dec res))
      (sequential? res) (mapv dec res)
      :else             res)))

(defn query-tag-variants
  "Tag vectors to query so a `file:<abs>` filter matches rows stored BEFORE
   (absolute) and AFTER (relative) this codec. Without a file tag, or without a
   resolvable root, the tags themselves only."
  [root tags]
  (let [enc (encode-tags root tags)]
    (if (and (some file-tag? tags) (not= enc (vec tags)))
      [(vec tags) enc]
      [(vec tags)])))

(defn locatable-rows
  "Response projection: each row's `:file` relative to `root-of` its scope
   (`(root-of row)` -> absolute dir or nil). A row outside its root keeps the
   absolute path, since that is still a file an agent can open; a row with no
   `:file` keeps none. Nil-valued keys are dropped so a compact row carries
   only what locates it. Pure."
  [root-of rows]
  (mapv (fn [row]
          (let [root (root-of row)
                f    (:file row)
                rel  (when (string? f) (relativize root f))]
            (into {}
                  (remove (comp nil? val))
                  (cond-> row rel (assoc :file rel)))))
        rows))

(defn locatable-response
  "`{:results rows' :roots {scope root}}` for a search answer: every row's
   `:file` relative to its own scope's root (`:scope` on the row, else
   `default-scope`), and each root stated once. `verbose?` returns the rows
   unchanged. Root lookups go through `anchor`, memoized per call.

   Each stated root also names the commit it was read at, under
   `:heads {scope sha}` (`head-of`: root -> sha or nil, default
   `worktree/head-sha-of`), so an answer read from the wrong checkout says so
   in one field. A root whose head cannot be read is left out of `:heads`."
  ([anchor default-scope rows verbose?]
   (locatable-response anchor default-scope rows verbose? wt/head-sha-of))
  ([anchor default-scope rows verbose? head-of]
   (if verbose?
     {:results (vec rows)}
     (let [a       (memo-anchor anchor)
           scope-of #(or (:scope %) default-scope)
           root-of  #(-root a (scope-of %))
           out      (locatable-rows root-of rows)
           roots    (into (sorted-map)
                          (keep (fn [s] (when-let [r (-root a s)] [s r])))
                          (distinct (keep scope-of rows)))
           heads    (into (sorted-map)
                          (keep (fn [[s r]] (when-let [h (head-of r)] [s h])))
                          roots)]
       (cond-> {:results out}
         (seq roots) (assoc :roots roots)
         (seq heads) (assoc :heads heads))))))
