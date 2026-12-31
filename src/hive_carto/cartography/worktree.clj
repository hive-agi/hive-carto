;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree
  "A linked git worktree as carto sees it: the SAME project at another commit
   plus a working diff, never a second project.

   THE DEFECT THIS OWNS
   --------------------
   A worktree is a full checkout, so it carries its own tracked
   `.hive-project.edn` and resolves to its parent's project-id. Two wrong
   answers followed from that, and both were measured:

     shadow   a scan run inside the worktree wrote the worktree's absolute
              paths under the PARENT's identity key. A qualified name IS that
              key and the last writer wins, so the worktree copy shadowed the
              real file (an earlier bug report).
     rescan   treating the worktree as a NEW project threw the parent's index
              away and rebuilt 84,775 forms per one-line edit, ~120 s and a
              full embedding pass each time.

   THE MODEL
   ---------
   A worktree gets its OWN identity key, derived from the parent's:

       <parent-id>@<branch>          e.g. hive-carto@feat~worktree-scope

   and that key INHERITS the parent's index on every read: a query scoped to
   the worktree fans out over [worktree parent], worktree rows first, so a
   declaration the worktree did not touch answers from the parent's row and a
   declaration it did touch answers from its own. A scan of the worktree
   indexes only the DELTA -- the files whose content differs from the parent
   checkout -- under the worktree key. Nothing is ever written under the
   parent's key from a worktree path, so the shadow cannot recur, and nothing
   the worktree left alone is ever re-indexed, so neither can the rescan.

   `/` is forbidden in the key because every scope resolver reads a slash as
   `path-like`. Git forbids `~` in a refname, so `~` stands in for `/` in the
   branch half and the encoding is reversible.

   STRATIFICATION
   --------------
     Domain    schemas, `scope-id`/`parse-scope-id`, `rebase-path`,
               `delta-paths`, `select-only`. Pure.
     Collect   `main-root-of`, `branch-of`, `worktree-dirs-of` read the
               on-disk shape git leaves (`.git` FILE -> gitdir -> commondir /
               HEAD / gitdir). Filesystem only: they answer from a JVM that
               cannot spawn a process. `git-delta` is the one collector that
               shells out, and it answers nil when it cannot -- `could not
               compute` is never spelled as `nothing changed`.
     Promote   `describe` folds the collectors into a WorktreeScope, or nil
               when `dir` is not a worktree of the SAME project.

   The project-id equality test is injected (`:project-id-fn`): this namespace
   does not know how carto canonicalizes a directory, and `config` -- which
   does -- requires this namespace, not the other way round."
  (:require [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; Domain (pure)
;; =============================================================================

(def separator
  "Joins the parent id and the branch half of a worktree scope id."
  "@")

(def slash-stand-in
  "Replaces `/` inside the branch half. Git refuses `~` in a refname, so the
   substitution is reversible."
  "~")

(def WorktreeScope
  "One linked worktree, resolved.

     :parent-id     the canonical project-id both checkouts declare
     :scope-id      the worktree's OWN identity key, `<parent-id>@<branch>`
     :branch        the branch the worktree has checked out, or a
                    `detached-<sha12>` label
     :main-dir      the main checkout's root
     :worktree-dir  the worktree's root"
  [:map
   [:parent-id    :string]
   [:scope-id     :string]
   [:branch       :string]
   [:main-dir     :string]
   [:worktree-dir :string]])

(def Delta
  "What differs between the worktree and its parent checkout, as paths
   RELATIVE to the worktree root.

     :changed    tracked files whose content differs from the parent HEAD
                 (added, modified, or deleted on the worktree side)
     :untracked  files git does not track and does not ignore"
  [:map
   [:changed   [:sequential :string]]
   [:untracked [:sequential :string]]])

(defn encode-branch
  "Branch name -> the branch half of a scope id. Pure."
  [branch]
  (str/replace (str branch) "/" slash-stand-in))

(defn decode-branch
  "Inverse of `encode-branch`. Pure."
  [encoded]
  (str/replace (str encoded) slash-stand-in "/"))

(defn scope-id
  "`<parent-id>@<encoded branch>`. Pure."
  [parent-id branch]
  (str parent-id separator (encode-branch branch)))

(defn parse-scope-id
  "Scope id -> {:parent-id :branch}, or nil for anything that is not a
   worktree scope id. The FIRST separator splits: a project-id never carries
   one, a branch may. Pure."
  [s]
  (when (string? s)
    (let [i (str/index-of s separator)]
      (when (and i (pos? i) (< (inc i) (count s)))
        {:parent-id (subs s 0 i)
         :branch    (decode-branch (subs s (inc i)))}))))

(defn worktree-scope-id?
  "True when `s` parses as a worktree scope id. Pure."
  [s]
  (some? (parse-scope-id s)))

(defn parent-of
  "The parent project-id of a worktree scope id; the id itself otherwise.
   Pure. Idempotent, so a caller can apply it without asking first."
  [s]
  (or (:parent-id (parse-scope-id s)) s))

(defn- with-slash [root]
  (let [root (str root)]
    (if (str/ends-with? root "/") root (str root "/"))))

(defn under?
  "True when absolute `path` lies under absolute `root` (or is it). Pure."
  [root path]
  (and (string? root) (string? path)
       (or (= root path)
           (str/starts-with? path (with-slash root)))))

(defn rebase-path
  "Move `path` from under `from-root` to the same relative position under
   `to-root`. A path not under `from-root` is returned unchanged. Pure.

   The read side uses this to answer a worktree-addressed request with the
   WORKTREE's copy of a file the parent's index located: the file is
   identical in both trees (it is not in the delta), so the relative address
   is the whole truth and the root is the caller's."
  [from-root to-root path]
  (if (under? from-root path)
    (if (= from-root path)
      (str to-root)
      (str (with-slash to-root) (subs path (count (with-slash from-root)))))
    path))

(defn delta-paths
  "Delta + worktree root -> the set of ABSOLUTE paths a delta scan indexes.
   Deleted files are dropped here: there is nothing on disk to index, and a
   deletion is reported separately by the caller that can see the store.
   Pure over `exists?`, which is injected."
  [worktree-dir {:keys [changed untracked]} exists?]
  (into #{}
        (comp (map #(str (with-slash worktree-dir) %))
              (filter exists?))
        (concat changed untracked)))

(defn select-only
  "Restrict `paths` to the members of `only` (absolute or worktree-relative,
   either spelling matches). nil `only` selects everything. Pure."
  [root only paths]
  (if (nil? only)
    paths
    (let [only (set only)
          hit? (fn [p]
                 (or (contains? only p)
                     (contains? only (str (with-slash root) p))
                     (and (under? root p)
                          (contains? only (subs p (count (with-slash root)))))))]
      (filter hit? paths))))

;; =============================================================================
;; Collect -- the on-disk shape git leaves. Filesystem only.
;; =============================================================================

(defn- file ^java.io.File [& parts]
  (reduce (fn [^java.io.File f p] (java.io.File. f (str p)))
          (java.io.File. (str (first parts)))
          (rest parts)))

(defn- read-utf8
  "The text of the file `f`, read in one piece, without a Reader's buffers."
  [^java.io.File f]
  (String. (java.nio.file.Files/readAllBytes (.toPath f))
           java.nio.charset.StandardCharsets/UTF_8))

(def ^:dynamic *read-file*
  "How this namespace and `scope` read a small file: File -> String."
  #'read-utf8)

(defn- read-trimmed [^java.io.File f]
  (r/rescue nil (when (.isFile f) (str/trim (*read-file* f)))))

(defn nearest-worktree-root
  "The root of the linked worktree containing `path`: the nearest directory
   at or above it whose `.git` is a FILE. nil when the first `.git` met is a
   DIRECTORY (a main checkout is not a worktree) or none is met. Filesystem
   only."
  [path]
  (r/rescue nil
    (when (string? path)
      (loop [^java.io.File d (.getCanonicalFile (java.io.File. ^String path))]
        (when d
          (let [g (java.io.File. d ".git")]
            (cond
              (.isFile g)      (.getPath d)
              (.isDirectory g) nil
              :else            (recur (.getParentFile d)))))))))

(defn gitdir-of
  "The admin directory a linked worktree's `.git` FILE points at
   (`<main>/.git/worktrees/<name>`), or nil when `dir` is not a linked
   worktree. Filesystem only."
  [dir]
  (r/rescue nil
    (let [g (file dir ".git")]
      (when (.isFile g)
        (let [line (read-trimmed g)]
          (when (and line (str/starts-with? line "gitdir:"))
            (let [p (str/trim (subs line (count "gitdir:")))
                  d (java.io.File. p)
                  d (if (.isAbsolute d) d (java.io.File. (file dir) p))]
              (when (.isDirectory d)
                (.getCanonicalFile d)))))))))

(defn- main-root-of-gitdir
  "The MAIN checkout root for the admin directory `gitdir`, or nil. Reads
   `commondir` alone."
  [^java.io.File gitdir]
  (r/rescue nil
    (when-let [^String rel (read-trimmed (java.io.File. gitdir "commondir"))]
      (let [main (if (str/starts-with? rel "/")
                   (java.io.File. rel)
                   (java.io.File. gitdir rel))
            root (.getParentFile (.getCanonicalFile main))]
        (when (and root (.isDirectory root))
          (.getPath root))))))

(defn main-root-of
  "The MAIN checkout root when `dir` is a linked git worktree, else nil.

   `<gitdir>/commondir` points back at the main `.git`, whose parent is the
   main checkout. Filesystem only; nil on anything unexpected."
  [dir]
  (r/rescue nil
    (when-let [^java.io.File gitdir (gitdir-of dir)]
      (main-root-of-gitdir gitdir))))

(defn head-branch
  "The branch the HEAD of the admin directory `gitdir` names:
   `ref: refs/heads/<branch>` -> `<branch>`; a detached HEAD (a bare sha)
   -> `detached-<first 12>`; nil otherwise. One file read."
  [^java.io.File gitdir]
  (when-let [head (read-trimmed (java.io.File. gitdir "HEAD"))]
    (cond
      (str/starts-with? head "ref: refs/heads/")
      (subs head (count "ref: refs/heads/"))

      (re-matches #"[0-9a-f]{7,64}" head)
      (str "detached-" (subs head 0 (min 12 (count head))))

      :else nil)))

(defn branch-of
  "The branch a linked worktree has checked out, read from its own HEAD
   (`head-branch`). nil when `dir` is not a linked worktree. Filesystem only."
  [dir]
  (some-> (gitdir-of dir) head-branch))

(def ^:private hex-digits (set "0123456789abcdef"))

(defn- sha-text?
  "True when `s` spells a full git object name (40 or 64 lowercase hex)."
  [s]
  (and (string? s)
       (contains? #{40 64} (count s))
       (every? hex-digits s)))

(defn- git-dir-at
  "The git admin directory of the checkout rooted at `d`: `d/.git` when it is
   a directory (a main checkout), the gitdir a `.git` FILE points at (a linked
   worktree), else nil."
  ^java.io.File [^java.io.File d]
  (let [g (java.io.File. d ".git")]
    (cond
      (.isDirectory g) (.getCanonicalFile g)
      (.isFile g)      (gitdir-of (.getPath d))
      :else            nil)))

(defn- common-dir-of
  "Where a git admin directory's shared refs live: its `commondir` target for
   a linked worktree, the directory itself for a main checkout."
  ^java.io.File [^java.io.File gitdir]
  (if-let [^String rel (read-trimmed (java.io.File. gitdir "commondir"))]
    (.getCanonicalFile (if (str/starts-with? rel "/")
                         (java.io.File. rel)
                         (java.io.File. gitdir rel)))
    gitdir))

(defn- packed-ref
  "The sha `packed-refs` under `common` records for `ref`, or nil."
  [^java.io.File common ^String ref]
  (when-let [text (read-trimmed (java.io.File. common "packed-refs"))]
    (some (fn [line]
            (let [[sha nm] (str/split line #" " 2)]
              (when (and (= nm ref) (sha-text? sha)) sha)))
          (str/split-lines text))))

(defn head-sha-of
  "The commit sha checked out in the git tree containing `path`: the nearest
   directory at or above it with a `.git` (directory or worktree file), its
   HEAD followed through loose refs, then `packed-refs`. nil when `path` lies
   in no git tree or HEAD names an unborn branch. Filesystem only, so it
   answers from a JVM that cannot spawn `git rev-parse`."
  [path]
  (r/rescue nil
    (when (and (string? path) (not (str/blank? path)))
      (loop [^java.io.File d (.getCanonicalFile (java.io.File. ^String path))]
        (when d
          (if-let [gitdir (git-dir-at d)]
            (let [head (read-trimmed (java.io.File. gitdir "HEAD"))]
              (cond
                (sha-text? head) head

                (and head (str/starts-with? head "ref: "))
                (let [ref    (str/trim (subs head (count "ref: ")))
                      common (common-dir-of gitdir)
                      loose  (some #(let [s (read-trimmed (java.io.File. ^java.io.File % ref))]
                                      (when (sha-text? s) s))
                                   [gitdir common])]
                  (or loose (packed-ref common ref)))

                :else nil))
            (recur (.getParentFile d))))))))

(defn admin-dirs-of
  "The admin directory of every linked worktree the main checkout at `main-dir`
   registers (`<main>/.git/worktrees/*`), as Files. [] when there are none.
   Reads no file."
  [main-dir]
  (or (r/rescue nil
        (into [] (filter #(.isDirectory ^java.io.File %))
              (.listFiles (file main-dir ".git" "worktrees"))))
      []))

(defn admin->worktree-dir
  "The root of the worktree the admin directory `admin` registers, or nil when
   that directory no longer exists (a pruned or deleted worktree). One file
   read."
  [^java.io.File admin]
  (r/rescue nil
    ;; `gitdir` holds `<worktree>/.git`
    (when-let [^String g (read-trimmed (java.io.File. admin "gitdir"))]
      (let [wt (.getParentFile (.getCanonicalFile (java.io.File. g)))]
        (when (and wt (.isDirectory wt))
          (.getPath wt))))))

(defn admin-recorded-worktree-dir
  "The root of the worktree the admin directory `admin` records, whether or not
   that directory still exists (a deleted worktree git has not pruned). One
   file read."
  [^java.io.File admin]
  (r/rescue nil
    (when-let [^String g (read-trimmed (java.io.File. admin "gitdir"))]
      (some-> (java.io.File. g) .getCanonicalFile .getParent))))

(m/=> admin-recorded-worktree-dir [:=> [:cat [:fn #(instance? java.io.File %)]] [:maybe :string]])

(defn worktree-dirs-of
  "Every linked worktree of the main checkout at `main-dir`, as
   `{:name :dir :branch}` rows read off `<main>/.git/worktrees/*`. A row
   whose `gitdir` file names a directory that no longer exists (a pruned or
   deleted worktree) is dropped. Filesystem only; [] when there are none."
  [main-dir]
  (into []
        (keep (fn [^java.io.File admin]
                (when-let [dir (admin->worktree-dir admin)]
                  {:name (.getName admin) :dir dir :branch (branch-of dir)})))
        (admin-dirs-of main-dir)))

(defn worktree-resident-paths
  "The members of `paths` that lie under any of `worktree-dirs` (absolute
   linked-worktree roots). Pure. A row for such a path never belongs under
   the main checkout's key."
  [worktree-dirs paths]
  (let [roots (filterv string? worktree-dirs)]
    (into [] (filter (fn [p] (boolean (some #(under? % p) roots)))) paths)))

;; =============================================================================
;; Collect -- the delta. The ONE spawn in this namespace.
;; =============================================================================

(defn- git
  "Run git under `dir`; the trimmed stdout on exit 0, nil otherwise."
  [dir & args]
  (r/rescue nil
    (let [{:keys [exit out]} (apply shell/sh "git" "-C" (str dir) args)]
      (when (zero? exit) (str/trim (str out))))))

(defn- split-nul [s]
  (vec (remove str/blank? (str/split (str s) #" "))))

(defn git-delta
  "What the worktree at `worktree-dir` changed relative to the main checkout
   at `main-dir`: `Delta`, or nil when git could not answer.

   The comparison point is the MAIN checkout's HEAD, because that is the
   commit the parent index was built from. A worktree branched off an older
   commit therefore also reports the files main has moved on since -- an
   over-approximation that costs a few extra files, where a merge-base would
   under-report and leave a stale parent row answering for a file the
   worktree sees differently.

   nil is the honest `could not compute`: no git, not a repository, a spawn
   that failed. A caller must not read it as an empty delta."
  [main-dir worktree-dir]
  (when-let [base (git main-dir "rev-parse" "HEAD")]
    (let [changed   (git worktree-dir "diff" "--name-only" "-z" base)
          untracked (git worktree-dir "ls-files" "--others" "--exclude-standard" "-z")]
      (when (and (some? changed) (some? untracked))
        {:changed   (split-nul changed)
         :untracked (split-nul untracked)}))))

;; =============================================================================
;; Promote
;; =============================================================================

(defn- worktree-scope-at
  "The WorktreeScope of the worktree `wt` whose admin directory is `gitdir`,
   when its main checkout declares the same non-blank project-id, else nil."
  [^java.io.File gitdir wt project-id-fn]
  (when-let [main (main-root-of-gitdir gitdir)]
    (let [pid (project-id-fn wt)]
      (when (and (string? pid) (not (str/blank? pid))
                 (= pid (project-id-fn main)))
        ;; a worktree with an unreadable HEAD is still that worktree; its own
        ;; directory name is the next-best stable label
        (let [branch (or (head-branch gitdir)
                         (.getName (java.io.File. (str wt))))]
          {:parent-id    pid
           :scope-id     (scope-id pid branch)
           :branch       branch
           :main-dir     main
           :worktree-dir wt})))))

(defn describe
  "`dir` -> WorktreeScope when it is a linked worktree whose main checkout
   declares the SAME project-id, else nil.

   `project-id-fn` is `(fn [dir] -> project-id | nil)`, injected: only the
   caller knows how carto canonicalizes a directory. A worktree whose main
   checkout belongs to a different project is left alone rather than
   silently retargeted."
  [dir {:keys [project-id-fn]}]
  (r/rescue nil
    (when-let [wt (nearest-worktree-root dir)]
      (when-let [^java.io.File gitdir (gitdir-of wt)]
        (worktree-scope-at gitdir wt project-id-fn)))))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> scope-id [:=> [:cat :string :string] :string])
(m/=> parse-scope-id [:=> [:cat :any] [:maybe [:map [:parent-id :string] [:branch :string]]]])
(m/=> worktree-scope-id? [:=> [:cat :any] :boolean])
(m/=> parent-of [:=> [:cat :any] :any])
(m/=> under? [:=> [:cat :any :any] :boolean])
(m/=> rebase-path [:=> [:cat :string :string :string] :string])
(m/=> delta-paths [:=> [:cat :string Delta ifn?] [:set :string]])
(m/=> nearest-worktree-root [:=> [:cat :any] [:maybe :string]])
(m/=> main-root-of [:=> [:cat :any] [:maybe :string]])
(m/=> branch-of [:=> [:cat :any] [:maybe :string]])
(m/=> worktree-dirs-of [:=> [:cat :any] [:sequential :map]])
(m/=> head-branch [:=> [:cat [:fn #(instance? java.io.File %)]] [:maybe :string]])
(m/=> admin-dirs-of [:=> [:cat :any] [:vector [:fn #(instance? java.io.File %)]]])
(m/=> admin->worktree-dir [:=> [:cat [:fn #(instance? java.io.File %)]] [:maybe :string]])

(m/=> worktree-resident-paths [:=> [:cat [:sequential :any] [:sequential :any]] [:vector :string]])
(m/=> git-delta [:=> [:cat :string :string] [:maybe Delta]])
(m/=> describe [:=> [:cat :any [:map [:project-id-fn ifn?]]] [:maybe WorktreeScope]])
