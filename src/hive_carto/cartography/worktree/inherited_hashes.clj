;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree.inherited-hashes
  "The stored content hashes of a linked worktree scope, split into the rows
   the worktree owns and the parent rows it inherits, keyed by the
   worktree's own paths.

     `inherit-hashes`   {path sha} -> {:own {path sha} :inherited {wt-path sha}}
     `split`            the same, for a scope directory that may or may not be
                        a worktree (`worktree-fn` decides)
     `inherited-stale`  the inherited rows whose worktree copy differs from
                        the parent's stored hash, as :modified stale entries"
  (:require [hive-carto.cartography.worktree :as wt]
            [malli.core :as m]))

(def ^:private Hashes [:map-of :string :string])

(def Split
  "`:own` the rows stored under the worktree's own paths (and any path
   outside the parent root); `:inherited` the parent's rows, rebased under
   the worktree root."
  [:map [:own Hashes] [:inherited Hashes]])

(defn inherit-hashes
  "Split `hashes` into `Split`. A key under `main-dir` and outside
   `worktree-dir` is rebased under `worktree-dir` and lands in `:inherited`,
   unless `:own` already holds the rebased path; every other key stays in
   `:own`. Pure."
  [main-dir worktree-dir hashes]
  (let [{:keys [own inherited]}
        (reduce-kv (fn [acc path sha]
                     (if (and (wt/under? main-dir path) (not (wt/under? worktree-dir path)))
                       (assoc-in acc [:inherited (wt/rebase-path main-dir worktree-dir path)] sha)
                       (assoc-in acc [:own path] sha)))
                   {:own {} :inherited {}}
                   hashes)]
    {:own       own
     :inherited (apply dissoc inherited (keys own))}))

(defn split
  "`Split` of `hashes` for the scope rooted at `scope-dir`.

   `worktree-fn` is `(fn [dir] -> {:main-dir :worktree-dir} | nil)`. When it
   answers nil (not a linked worktree, or `scope-dir` is nil) every row is
   `:own` and nothing is inherited."
  [worktree-fn scope-dir hashes]
  (if-let [{:keys [main-dir worktree-dir]} (when scope-dir (worktree-fn scope-dir))]
    (inherit-hashes main-dir worktree-dir hashes)
    {:own hashes :inherited {}}))

(defn inherited-stale
  "Stale entries for the `inherited` rows: `{:file path :change :modified}`
   for each path whose current hash (`hash-fn`, path -> sha | nil) differs
   from the inherited sha. A path whose hash is nil (absent in the worktree)
   or equal to the inherited sha yields nothing. Pure over `hash-fn`."
  [hash-fn inherited]
  (reduce-kv (fn [acc path sha]
               (let [current (hash-fn path)]
                 (if (and (some? current) (not= sha current))
                   (conj acc {:file path :change :modified})
                   acc)))
             []
             inherited))

(m/=> inherit-hashes [:=> [:cat :string :string Hashes] Split])
(m/=> split [:=> [:cat ifn? [:maybe :string] Hashes] Split])
(m/=> inherited-stale [:=> [:cat ifn? Hashes]
                       [:vector [:map [:file :string] [:change [:= :modified]]]]])
