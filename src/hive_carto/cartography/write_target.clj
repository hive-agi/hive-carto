;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.write-target
  "Where a write may land.

   A line number means something only in the bytes the caller read it from.
   A nameless write-form (:file + :target-line) therefore has to splice that
   exact file, and the carto server's working directory is the wrong anchor
   for a relative path: the JVM was started in one checkout (the main one),
   while the caller may be working in a linked worktree of the same project.
   Resolving there replaced whatever form sat at that line in the OTHER
   checkout (tool an earlier bug report).

   A qn resolves through the index, whose rows for files a worktree did not
   touch carry the MAIN checkout's path. A qn-addressed write under a
   worktree scope (write-form, and every refactor-tx op) therefore moves the
   row's file into the scope's checkout, and refuses when it cannot (tool
   frictions 20261023193818-0f508dac)."
  (:require [hive-carto.cartography.config :as config]
            [hive-carto.carto-editing.write-diff :as write-diff]))

(defn positional-target
  "The file a nameless (line-addressed) write may splice, as {:file abs}, or
   {:error message} when it may not.

   - an absolute `file` is used as given;
   - a relative `file` resolves against the checkout `scope` names
     (`config/scope-write-root`), never against the server's working
     directory;
   - a relative `file` under a scope that names no checkout is refused;
   - a target outside the checkout `scope` names is refused
     (`config/worktree-write-refusal`).
   Filesystem only."
  [file scope]
  (let [f (java.io.File. ^String (str file))]
    (if-let [abs (if (.isAbsolute f)
                   (.getPath f)
                   (some-> (config/scope-write-root scope)
                           (java.io.File. ^String (str file))
                           .getPath))]
      (if-let [refusal (config/worktree-write-refusal scope abs "write-form")]
        {:error refusal}
        {:file abs})
      {:error (str "write-form refused (data-safety): :file " (pr-str file)
                   " is relative and scope " (pr-str scope) " names no checkout"
                   " to resolve it in. A line-addressed write must name the exact"
                   " file the line was read from: pass an absolute :file, or a"
                   " :scope naming the checkout (its path or <pid>@<branch> id)."
                   " Nothing was written.")})))

(defn qn-write-file
  "The file a qn-resolved write addresses under `scope`: the index's `file`
   moved into the checkout `scope` names (a linked worktree by its
   `<pid>@<branch>` id or path, or an absolute checkout path) when that
   checkout holds a copy; `file` unchanged otherwise, and under a bare
   project-id scope. Filesystem only."
  [scope file]
  (write-diff/in-scope-checkout scope file))

(defn qn-write-refusal
  "nil when a write resolved from a qn may splice `resolved-file` under
   `scope`; the data-safety refusal string of
   `config/worktree-write-refusal` when `scope` bounds a checkout and the
   file lies outside it (the worktree holds no copy of it). A write whose
   caller named the file (`named-file` non-nil) is not judged here: path
   containment owns it. Filesystem only."
  [named-file scope resolved-file op]
  (when (and (nil? named-file) (string? resolved-file))
    (config/worktree-write-refusal scope resolved-file op)))
