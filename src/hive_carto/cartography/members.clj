;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.members
  "A project's MEMBERS: the nested directories that declare a project of their
   own in a `.hive-project.edn`. A file belongs to exactly one scope, the one
   declared by its NEAREST manifest, so a scope's universe is its directory
   MINUS its members' directories.

   THE DEFECT THIS OWNS
   --------------------
   `~/PP/bookstore` is a workspace of microservices, and five of them ship an
   `internal/domain/ports.go`. Polyglot qns are built from the path relative
   to the scanned root, so a scan of the workspace minted IDENTICAL qns for
   five unrelated services, and a member's staleness read its siblings' edits
   (an earlier design decision, D1/D1b). Bounding every scope by its
   members makes both impossible: the workspace never holds a member's file,
   so a qn is only ever unique within one service.

   STRATIFICATION
   --------------
     Domain    `resident-paths`, `outside-members`. Pure.
     Collect   `declared-id`, `member-dir?`, `member-roots`. Filesystem reads
               only, never a write, never a process.

   This namespace depends on nothing else in carto, so the walker, the scan
   pipeline and the reap can all consult it without a cycle."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; Domain (pure)
;; =============================================================================

(def MemberRoot
  "One nested project: its canonical directory and the id it declares."
  [:map
   [:dir        :string]
   [:project-id :string]])

(defn- with-slash [root]
  (let [root (str root)]
    (if (str/ends-with? root "/") root (str root "/"))))

(defn- under?
  [root path]
  (and (string? root) (string? path)
       (or (= root path) (str/starts-with? path (with-slash root)))))

(defn resident-paths
  "The members of absolute `paths` that lie under one of `roots` (MemberRoots
   or plain directory strings). Pure."
  [roots paths]
  (let [dirs (mapv #(if (map? %) (:dir %) (str %)) roots)]
    (if (empty? dirs)
      []
      (filterv (fn [p] (some #(under? % p) dirs)) paths))))

(defn outside-members
  "Keep the items of `xs` whose path — `(path-fn x)`, absolute or relative to
   `root` — lies under NO member root. Pure. The single filter both the
   polyglot store path and anything else that must respect member bounds use."
  [root roots path-fn xs]
  (let [dirs (mapv #(if (map? %) (:dir %) (str %)) roots)]
    (if (empty? dirs)
      (vec xs)
      (let [abs (fn [p]
                  (let [p (str p)]
                    (if (str/starts-with? p "/") p (str (with-slash root) p))))]
        (filterv (fn [x]
                   (let [p (some-> (path-fn x) abs)]
                     (not (and p (some #(under? % p) dirs)))))
                 xs)))))

;; =============================================================================
;; Collect (filesystem reads)
;; =============================================================================

(def skip-dirs
  "Directory names never descended when looking for members: build output,
   vendored trees, VCS metadata and worktree holders. A manifest inside these
   is a copy, not a project."
  #{".git" ".hg" ".svn" "node_modules" "target" "dist" "build" "out"
    "classes" ".cpcache" ".shadow-cljs" ".clj-kondo" ".lsp" ".idea"
    ".vscode" ".claude" "vendor" ".venv" "venv" "__pycache__" ".gradle"
    ".cache"})

(defn declared-id
  "Non-blank `:project-id` declared by the `.hive-project.edn` directly in
   `dir`, or nil. Never throws."
  [dir]
  (when (and dir (not (str/blank? (str dir))))
    (let [f (java.io.File. (str dir) ".hive-project.edn")]
      (when (.isFile f)
        (let [pid (:project-id (r/rescue nil (edn/read-string (slurp f))))]
          (when (and pid (not (str/blank? (str pid))))
            (str pid)))))))

(defn member-dir?
  "True when `dir` declares a project whose id differs from `own-id`. A nested
   manifest re-declaring the SAME id (a vendored copy, a worktree checkout of
   the same project) is not a member; worktrees are owned by
   `cartography.worktree`."
  [own-id dir]
  (let [pid (declared-id dir)]
    (boolean (and pid (not= pid (some-> own-id str))))))

(def default-max-depth
  "How deep under a project to look for members. Deep enough for
   `workspace/group/service`, shallow enough to stay a cheap walk."
  6)

(defn member-roots
  "The TOPMOST member directories under `project-dir`, as [MemberRoot], sorted
   by dir. Descent stops at a member: a member's own members are its concern,
   and the prefix already bounds them. `project-dir` itself is never a member.

   `own-id` defaults to what `project-dir` itself declares; a directory that
   declares nothing treats every nested declaration as a member. Returns []
   when `project-dir` is not a readable directory."
  ([project-dir] (member-roots project-dir nil))
  ([project-dir {:keys [own-id max-depth] :or {max-depth default-max-depth}}]
   (r/rescue []
     (let [root (java.io.File. (str project-dir))]
       (if-not (.isDirectory root)
         []
         (let [own (or own-id (declared-id (.getPath root)))]
           (loop [queue [[root 0]] acc []]
             (if-let [[^java.io.File d depth] (first queue)]
               (let [children (when (< depth max-depth)
                                (filter (fn [^java.io.File c]
                                          (and (.isDirectory c)
                                               (not (contains? skip-dirs (.getName c)))))
                                        (or (.listFiles d) [])))
                     {members true others false}
                     (group-by #(member-dir? own (.getPath ^java.io.File %)) children)]
                 (recur (into (subvec (vec queue) 1)
                              (map (fn [c] [c (inc depth)]))
                              others)
                        (into acc
                              (map (fn [^java.io.File c]
                                     ;; ABSOLUTE, not canonical: index rows and
                                     ;; the staleness walk both key files by
                                     ;; their absolute path, so a canonical
                                     ;; root would miss them under a symlink.
                                     {:dir        (.getAbsolutePath c)
                                      :project-id (declared-id (.getPath c))}))
                              members)))
               (vec (sort-by :dir acc))))))))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> resident-paths [:=> [:cat [:sequential :any] [:sequential :string]] [:vector :string]])
(m/=> declared-id [:=> [:cat :any] [:maybe :string]])
(m/=> member-dir? [:=> [:cat :any :any] :boolean])
(m/=> member-roots
      [:function
       [:=> [:cat :any] [:vector MemberRoot]]
       [:=> [:cat :any [:maybe :map]] [:vector MemberRoot]]])
