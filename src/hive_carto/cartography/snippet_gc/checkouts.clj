;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.snippet-gc.checkouts
  "Where the scopes `snippet-gc` judges live on disk.

     Locate   parent project-id -> its main checkout dirs (`checkout-locator`)
     List     main checkout -> the branch labels its worktrees hold, each
              with the worktree dirs (`checkout-worktrees`)"
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree.locate :as wt-locate]))

;; =============================================================================
;; Worktrees of a checkout
;; =============================================================================

(defn ref->branch
  "`refs/heads/a/b` -> \"a/b\"; `refs/remotes/origin/a/b` -> \"a/b\";
   anything else (including a remote's HEAD) -> nil. Pure."
  [ref]
  (cond
    (str/starts-with? ref "refs/heads/")
    (subs ref (count "refs/heads/"))

    (str/starts-with? ref "refs/remotes/")
    (let [rest (subs ref (count "refs/remotes/"))
          i    (str/index-of rest "/")]
      (when i
        (let [b (subs rest (inc i))]
          (when-not (= "HEAD" b) b))))))

(defn- git-lines [dir & args]
  (let [p   (.start (ProcessBuilder. ^java.util.List (into ["git" "-C" dir] args)))
        out (slurp (.getInputStream p))]
    (when (zero? (.waitFor p))
      (remove str/blank? (str/split-lines out)))))

(defn porcelain-worktrees
  "`git worktree list --porcelain` lines -> [{:dir :head :branch}] for every
   worktree git does not call prunable. :branch is absent when detached. Pure."
  [lines]
  (->> lines
       (reduce (fn [acc line]
                 (let [[k v] (str/split line #" " 2)]
                   (if (= "worktree" k)
                     (conj acc {:dir v})
                     (if (empty? acc)
                       acc
                       (update acc (dec (count acc)) merge
                               (case k
                                 "HEAD"     {:head v}
                                 "branch"   {:branch (ref->branch v)}
                                 "prunable" {:prunable? true}
                                 nil))))))
               [])
       (into [] (comp (remove :prunable?)
                      (map #(select-keys % [:dir :head :branch]))))))

(defn- rebasing-branch
  "The branch a linked worktree is rebasing (its HEAD is detached meanwhile),
   or nil."
  [dir]
  (when-let [^java.io.File gitdir (wt/gitdir-of dir)]
    (some (fn [state]
            (let [f (java.io.File. gitdir (str state "/head-name"))]
              (when (.isFile f)
                (ref->branch (str/trim (slurp f))))))
          ["rebase-merge" "rebase-apply"])))

(defn- worktree-labels
  "Every branch half a scan of this worktree may have written rows under."
  [{:keys [dir head branch]}]
  (if branch
    [branch]
    (keep identity
          [(when head (str "detached-" (subs head 0 (min 12 (count head)))))
           (rebasing-branch dir)])))

(defn- outside-git?
  "Does the existing directory `dir` belong to no git repository? True when no
   `.git` is met at or above it, or the first one met is a FILE whose admin
   directory is gone."
  [dir]
  (loop [^java.io.File d (.getCanonicalFile (java.io.File. (str dir)))]
    (if (nil? d)
      true
      (let [g (java.io.File. d ".git")]
        (cond
          (.isDirectory g) false
          (.isFile g)      (nil? (wt/gitdir-of (.getPath d)))
          :else            (recur (.getParentFile d)))))))

(defn checkout-worktrees
  "{branch label #{worktree dir}} for every worktree of the main checkout at
   `dir` or of a git checkout nested under it. A ref no worktree holds is not
   listed. :not-a-checkout when neither `dir` nor anything nested under it is
   in git; nil when git cannot be read for any checkout found."
  [dir]
  (let [roots (cond->> (wt-locate/nested-checkouts dir)
                (not (outside-git? dir)) (cons dir))]
    (if (empty? roots)
      :not-a-checkout
      (let [listings (mapv #(git-lines % "worktree" "list" "--porcelain") roots)]
        (when (every? seq listings)
          (reduce (fn [m [label d]] (update m label (fnil conj #{}) d))
                  {}
                  (for [listing  listings
                        worktree (porcelain-worktrees listing)
                        label    (worktree-labels worktree)]
                    [label (:dir worktree)])))))))

(defn labels-of
  "A `checkout-worktrees` answer -> its label set; :not-a-checkout and nil
   pass through. Pure."
  [worktrees]
  (if (map? worktrees) (into #{} (keys worktrees)) worktrees))

(defn checkout-branches
  "Every branch label checked out in a worktree of the main checkout at `dir`
   or of a git checkout nested under it, else what `checkout-worktrees`
   answers."
  [dir]
  (labels-of (checkout-worktrees dir)))

;; =============================================================================
;; Checkouts of a project
;; =============================================================================

(defn declared-checkouts
  "Candidate dirs + (dir -> declared project-id) -> fn of parent-id -> the
   MAIN checkout dirs among `dirs` whose own `.hive-project.edn` declares it.
   Linked worktrees are folded onto their main checkout."
  [dirs direct-project-id]
  (fn [parent-id]
    (into #{}
          (comp (filter string?)
                (filter #(= parent-id (direct-project-id %)))
                (map #(or (wt/main-root-of %) %)))
          dirs)))

(defn manifest-checkouts
  "Manifest paths + (dir -> declared project-id) -> fn of parent-id -> the
   MAIN checkout dirs whose own `.hive-project.edn` declares it. Linked
   worktrees are folded onto their main checkout."
  [manifest-paths direct-project-id]
  (declared-checkouts (map #(str (.getParentFile (java.io.File. ^String %))) manifest-paths)
                      direct-project-id))

(defn resolved-checkouts
  "(parent-id -> dir) + (dir -> declared project-id) -> fn of parent-id ->
   the main checkout of the dir `resolve-dir` answers, ONLY when that dir
   itself declares parent-id. A resolver that guesses a path (or throws)
   locates nothing."
  [resolve-dir direct-project-id]
  (fn [parent-id]
    (let [dir (try (resolve-dir parent-id) (catch Throwable _ nil))]
      ((declared-checkouts [dir] direct-project-id) parent-id))))

(defn scan-state-dirs
  "Pure: {scope-id state} -> every absolute dir it names: a row's
   :project-dir, and a row keyed by an absolute path."
  [states]
  (into #{}
        (comp (mapcat (fn [[k v]] [k (when (map? v) (:project-dir v))]))
              (filter #(and (string? %) (str/starts-with? % "/"))))
        states))

(defn fallback-checkouts
  "Locators (fn of parent-id -> dirs) -> fn of parent-id -> `primary`'s
   dirs when it locates any, else the union of every fallback's dirs."
  [primary & fallbacks]
  (fn [parent-id]
    (or (not-empty (set (primary parent-id)))
        (into #{} (mapcat #(% parent-id)) fallbacks))))

(defn checkout-locator
  "Memoized fn of parent-id -> the main checkout dirs carto can locate for it:
   the manifests it has observed present; when none declares the parent-id,
   the dir carto config resolves it to plus every dir a scan-state row names,
   each kept only when it declares the parent-id itself. `states` is a delay
   of {scope-id state}."
  [{:keys [manifest-paths resolve-dir direct-project-id]} states]
  (let [dpid   (memoize (or direct-project-id
                            (requiring-resolve 'hive-carto.cartography.scope/direct-project-id)))
        paths  (or manifest-paths
                   (let [snap (requiring-resolve 'hive-carto.cartography.scope/manifest-snapshot)]
                     (keep (fn [[path seen]] (when seen path)) (snap))))
        dir-of (or resolve-dir
                   (requiring-resolve 'hive-carto.cartography.config/scope->project-dir))
        dirs   (delay (scan-state-dirs @states))]
    (memoize (fallback-checkouts (manifest-checkouts paths dpid)
                                 (resolved-checkouts dir-of dpid)
                                 (fn [pid] ((declared-checkouts @dirs dpid) pid))))))

(defn scope-dirs
  "(parent-id -> checkouts) + (checkout -> `checkout-worktrees`) -> fn of plan
   row -> the dirs whose use counts as use of the row's scope: the path itself
   for a path scope, the worktrees holding its branch for a worktree scope."
  [locate worktrees-of]
  (fn [{:keys [scope-id parent-id branch]}]
    (if (str/blank? branch)
      [scope-id]
      (into [] (comp (map worktrees-of) (filter map?) (mapcat #(get % branch)))
            (locate parent-id)))))

(m/=> ref->branch [:=> [:cat :string] [:maybe :string]])
