;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.worktree
  "Worktree-delta indexing for the scan pipeline.

   Extracted from `hive-carto.cartography.scan` (an earlier bug report,
   split item 4). The facade keeps Var aliases at the original FQNs. Calls
   back into that facade resolve at invocation time, preserving its
   with-redefs seams without a circular require."
  (:require [clojure.string :as str]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.tier :as scan-tier]
            [hive-carto.cartography.worktree :as wt]))

;; These operations stay owned by scan. Do not capture their root values:
;; worktree-inherit-test (and callers) redefine the facade Vars.
(defn- scan-project-full! [params]
  ((requiring-resolve 'hive-carto.cartography.scan/scan-project-full!) params))

(defn- scan-files! [params]
  ((requiring-resolve 'hive-carto.cartography.scan/scan-files!) params))

(defn- store-hashes! [file-hashes project-id]
  ((requiring-resolve 'hive-carto.cartography.scan/store-hashes!) file-hashes project-id))

(defn- file-content-hash [path]
  ((requiring-resolve 'hive-carto.cartography.scan/file-content-hash) path))

(defn- clojure-tier-path?
  "True when the Clojure tier indexes `path`: a Clojure dialect source, or
   an .edn file (which `scan-files!` walks in itself)."
  [path]
  (or (scan-tier/clojure-tier-file? path)
      (str/ends-with? (str path) ".edn")))

(defn worktree-tier-note
  "Pure. One line naming what each tier does with a worktree delta of
   `delta-files` files, `clojure-files` of them Clojure-tier."
  [delta-files clojure-files]
  (let [other (- delta-files clojure-files)]
    (str "clojure tier: " clojure-files " of delta " delta-files
         "; polyglot tier: " other " non-Clojure file(s)"
         (if (pos? other)
           ", indexed by the background polyglot leg (command='status' :polyglot-leg)"
           ", nothing to index"))))

(defn scan-worktree-delta!
  "Index a linked worktree as the DELTA over its parent's index.

   The parent checkout's index already describes every file the worktree did
   not touch, and `scope/resolve-scope` reads it through the worktree's own
   scope id. So the only files worth indexing under that id are the ones
   whose content differs from the parent HEAD, plus the untracked ones:
   `worktree/git-delta`. They go through `scan-files!`, the incremental path,
   under the worktree's identity key, and their hashes are recorded under it
   so the delta gate and `auto` see the worktree as a baseline of its own.

   Measured motive: three one-line edits inside a ClojureWasm worktree cost
   three whole-scope rescans of 5,238 files (~120 s each) and left the edited
   file unaddressable.

   `:worktree` on the report names what happened: `:strategy :delta` with the
   file counts, or `:strategy :full` with `:reason :delta-unavailable` when
   git could not answer, in which case the whole worktree is indexed under
   its OWN key (expensive, never shadowing) and a warning says so.

   Only the Clojure tier's files are scanned here; the polyglot leg reads the
   same delta through `handlers.polyglot.leg`. `:other-files` and `:tiers`
   (`worktree-tier-note`) say so on the report."
  [{:keys [scope]} {:keys [project-id project-dir worktree]}]
  (let [{:keys [main-dir worktree-dir]} worktree
        delta (wt/git-delta main-dir worktree-dir)]
    (if (nil? delta)
      (-> (scan-project-full! {:scope scope})
          (assoc :worktree (assoc worktree :strategy :full :reason :delta-unavailable))
          (update :warnings (fnil conj [])
                  (str "worktree " worktree-dir " indexed in FULL under " project-id
                       ": git could not report its delta against " main-dir)))
      (let [all-files (wt/delta-paths worktree-dir delta
                                      #(.isFile (java.io.File. ^String %)))
            clj-files (vec (sort (filter clojure-tier-path? all-files)))
            report    (if (seq clj-files)
                        (scan-files! {:scope project-id :files clj-files :force? true})
                        {:snippets 0 :edges 0 :updated-files 0 :errors [] :warnings []})
            hashes    (when (seq clj-files)
                        (store-hashes! (discovery/file-hashes-for
                                        {:files clj-files :content-hash file-content-hash})
                                       project-id))]
        (assoc report
               :files    (count clj-files)
               :hashes   (count clj-files)
               :worktree (assoc worktree
                                :strategy      :delta
                                :delta-files   (count all-files)
                                :clojure-files (count clj-files)
                                :other-files   (- (count all-files) (count clj-files))
                                :tiers         (worktree-tier-note (count all-files) (count clj-files))
                                :deleted       (count (remove #(.isFile (java.io.File. ^String (str project-dir "/" %)))
                                                              (:changed delta)))
                                :hash-summary  (select-keys (or hashes {}) [:added :updated :preserved])))))))
