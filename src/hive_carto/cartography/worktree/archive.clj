;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree.archive
  "Copy-first for `carto worktree-reap`: before a retired worktree scope's
   rows are purged, they are written out as an EDN archive, and the purge
   runs only once the archive is on disk (an earlier design decision,
   migrate by copy).

   STRATIFICATION
     Domain    `archive-file` (pure): where a scope's archive goes.
     Boundary  `collect-scope!` reads the scope's carto entries and edges;
               `write-archive!` spits them. Each answers a hive-dsl Result,
               so a failed copy is an error the caller must see, never a
               silent 'nothing to archive'.

   LOCATION. `<root>/reaped/<scope-id>-<ms>.edn`, root being the
   `hive.carto.data-dir` system property, else `<user.home>/.cache/hive-carto`
   (the home directory is read at run time, never stored)."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.vectordb-facade :as vectordb]
            [clojure.edn]))

(defn data-root
  "The carto data directory: `hive.carto.data-dir`, else
   `<user.home>/.cache/hive-carto`."
  []
  (or (not-empty (System/getProperty "hive.carto.data-dir"))
      (str (java.io.File. (System/getProperty "user.home") ".cache/hive-carto"))))

(defn- safe-name
  "`scope-id` with every character outside [A-Za-z0-9._@~-] replaced by `_`,
   char by char, no pattern compiled."
  [scope-id]
  (apply str (map (fn [c]
                    (if (or (Character/isLetterOrDigit (char c))
                            (contains? #{\. \_ \@ \~ \-} c))
                      c
                      \_))
                  (str scope-id))))

(defn archive-file
  "Pure: the archive path of `scope-id` at time `ms` under `root`."
  [root scope-id ms]
  (str (java.io.File. (java.io.File. (str root) "reaped")
                      (str (safe-name scope-id) "-" ms ".edn"))))

(def ^:dynamic ^:private edge-batch-size
  "Most edge entities pulled by one query. A retired scope holds ~30k edges,
   and one pull over all of them missed its deadline. Dynamic only so a test
   can shrink it; production reads the root value."
  2000)

(defn- scope-edge-eids
  "The entity ids of every cartography edge of `scope-id`, sorted. Ids only,
   no payload: cheap to read even for a large scope."
  [scope-id]
  (->> (slots/query :carto
                    '[:find ?e
                      :in $ ?scope
                      :where [?e :kg-edge/scope ?scope]]
                    [scope-id])
       (map first)
       sort
       vec))

(defn- pull-edges
  "Every attribute of the edge entities `eids`, one bounded query per
   `edge-batch-size` ids, as a vector of edge maps."
  [eids]
  (into []
        (mapcat (fn [batch]
                  (map first (slots/query :carto
                                          '[:find (pull ?e [*])
                                            :in $ [?e ...]
                                            :where [?e :kg-edge/scope _]]
                                          [(vec batch)]))))
        (partition-all edge-batch-size eids)))

(defn collect-scope!
  "Boundary: every carto entry (with content) and every cartography edge of
   `scope-id`, as {:entries [...] :edges [...]}. Result.

   The entries are read with `:limit :all`, page by page where the store can
   page: the archive must be COMPLETE, and the old single 500000-row read with
   content both missed its deadline on a large store and silently truncated
   a larger scope.

   The edges are read as entity ids first, then pulled in batches of
   `edge-batch-size`. An absent :query slot is the error
   :worktree/archive-edges-unavailable, never an empty edge list: the purge
   that follows an ok archive would otherwise drop edges that were never
   copied."
  [scope-id]
  (if-not (slots/available? :query)
    (r/err :worktree/archive-edges-unavailable
           {:scope   scope-id
            :message "no :query slot to read the scope's edges; refusing an archive without them"})
    (r/try-effect* :worktree/archive-collect-failed
      {:entries (vec (vectordb/query-entries :tags ["carto"] :project-id scope-id
                                             :limit :all :include-content? true))
       :edges   (pull-edges (scope-edge-eids scope-id))})))

(defn write-archive!
  "Boundary: spit `payload` to `file`, creating its parent. Result
   {:file path :entries N :edges N}.

   The archive is printed with `*print-length*`/`*print-level*` unbound, so a
   caller's REPL setting can never truncate it, and is READ BACK before it is
   reported: a purge relies on it only when the file parses back EQUAL to the
   payload (every row's identity and content, not only the entry and edge
   counts)."
  ([file payload]
   (write-archive! file payload
                   #(clojure.edn/read-string {:default tagged-literal} (slurp %))))
  ([file payload read-back-fn]
   (r/try-effect* :worktree/archive-write-failed
     (let [f (java.io.File. (str file))]
       (.mkdirs (.getParentFile f))
       (binding [*print-length* nil *print-level* nil]
         (spit f (pr-str payload)))
       (when-not (and (.isFile f) (pos? (.length f)))
         (throw (ex-info "archive not on disk after write" {:file (str f)})))
       (let [back (read-back-fn f)]
         (when-not (= payload back)
           (throw (ex-info "archive read back differs" {:file (str f)}))))
       {:file    (.getPath f)
        :entries (count (:entries payload))
        :edges   (count (:edges payload))}))))

(defn archive-scope!
  "Copy one scope out before it is purged: collect, then write to
   `archive-file` under `data-root`. `extra` (its scan-state rows, the git
   verdict) rides along. Result {:file :entries :edges}."
  ([scope-id extra] (archive-scope! scope-id extra (data-root)))
  ([scope-id extra root]
   (r/let-ok [rows (collect-scope! scope-id)]
     (write-archive! (archive-file root scope-id (System/currentTimeMillis))
                     (merge {:scope-id scope-id :archived-at (str (java.time.Instant/now))}
                            extra rows)))))
