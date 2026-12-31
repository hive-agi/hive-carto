;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-scope
  "Containment gate for CartoPatch file paths.

   Normalizes every path a patch carries against a scope's canonical project
   root: relative paths resolve under the root, absolute paths are
   canonicalized, and anything landing outside the root is refused before any
   filesystem effect runs.

   `require-file?` selects the strictness: true rejects a path-bearing op that
   carries no :file at all (formula-lowered patches always name their files);
   false leaves such ops untouched, for qn-addressed ops whose file is
   resolved later from the scoped index.

   Error keys: :patch/unresolvable-scope :patch/file-missing
   :patch/file-invalid :patch/outside-scope :patch/conflicting-files
   :patch/unsupported-variant"
  (:require [hive-dsl.result :as r]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-spi.log.ports :as log]))

(def file-op-variants
  "CartoPatch variants that address a file."
  #{:patch/delete-form
    :patch/insert-form
    :patch/replace-form
    :patch/add-require
    :patch/remove-require
    :patch/create-file
    :patch/alias-def
    :patch/edn-assoc-in
    :patch/edn-dissoc-in
    :patch/insert-declare})

(defn canonical-project-root
  "Canonical directory File for `project-dir`.
   r/ok File | r/err :patch/unresolvable-scope."
  [scope project-dir]
  (try
    (let [root (.getCanonicalFile (io/file project-dir))]
      (if (.isDirectory root)
        (r/ok root)
        (r/err :patch/unresolvable-scope
               {:scope scope
                :project-dir (.getPath root)
                :reason :not-a-directory})))
    (catch Exception e
      (r/err :patch/unresolvable-scope
             {:scope scope
              :project-dir project-dir
              :message (ex-message e)}))))

(defn scope->canonical-root
  "Resolve `scope` (project-id or absolute path) to its canonical project root.
   r/ok File | r/err :patch/unresolvable-scope.

   cartography.config is resolved lazily so carto-editing keeps no load-time
   edge into cartography."
  [scope]
  (if-not (and (string? scope) (not (str/blank? scope)))
    (r/err :patch/unresolvable-scope {:scope scope :reason :blank})
    (let [dir (r/rescue nil
                (when-let [f (requiring-resolve
                              'hive-carto.cartography.config/scope->project-dir)]
                  (f scope)))]
      (if (str/blank? (str dir))
        (r/err :patch/unresolvable-scope {:scope scope :reason :no-project-dir})
        (canonical-project-root scope (str dir))))))

(defn outside-scope-hint
  "The next step for a path that lies outside its scope root. Pure.

   The bare `:patch/outside-scope` keyword sent agents around carto: four
   creating a /tmp diagnostic shim fell back to a raw file write (frictions
   20261007211332-62dd1130 and siblings, hypothesis 20261008101003-053d8ea0),
   although create-file already writes a file outside every project when its
   :scope IS a directory that holds it. The containment stays; the refusal
   now names the way through it."
  [{:keys [resolved-file project-dir]}]
  (let [parent (some-> resolved-file io/file .getParent)]
    (str resolved-file " lies outside the scope root " project-dir
         ". Carto writes only inside the scope it is given. For a file outside"
         " this project (a scratch or diagnostic file), pass :scope as an"
         " existing directory that contains it"
         (when parent (str ", e.g. an existing ancestor of " parent))
         ".")))

(defn normalize-file-under-root
  "Canonical absolute path string for `file`, resolved under `root`.
   Relative paths join `root`; absolute paths are canonicalized in place.
   r/ok String | r/err :patch/file-missing | :patch/file-invalid |
   :patch/outside-scope."
  [root file]
  (if-not (and (string? file) (not (str/blank? file)))
    (r/err :patch/file-missing {:file file})
    (try
      (let [raw       (io/file file)
            joined    (if (.isAbsolute raw) raw (io/file root file))
            candidate (.getCanonicalFile joined)
            root-path (.toPath root)
            cand-path (.toPath candidate)]
        (if (and (not= root-path cand-path)
                 (.startsWith cand-path root-path))
          (r/ok (.getPath candidate))
          (let [where {:file file
                       :resolved-file (.getPath candidate)
                       :project-dir (.getPath root)}]
            (r/err :patch/outside-scope
                   (assoc where :hint (outside-scope-hint where))))))
      (catch Exception e
        (r/err :patch/file-invalid
               {:file file
                :project-dir (.getPath root)
                :message (ex-message e)})))))

(defn normalize-atomic-op
  "Normalize :file and [:target :file] of a single path-bearing op under `root`.
   When both are absent: r/err :patch/file-missing if `require-file?`, else the
   op unchanged. r/ok op' | r/err."
  [root op require-file?]
  (let [top-file    (:file op)
        target-file (get-in op [:target :file])]
    (if (and (nil? top-file) (nil? target-file))
      (if require-file?
        (r/err :patch/file-missing {:variant (:adt/variant op)})
        (r/ok op))
      (let [top-result    (when (some? top-file)
                            (normalize-file-under-root root top-file))
            target-result (when (some? target-file)
                            (normalize-file-under-root root target-file))]
        (cond
          (and top-result (r/err? top-result)) top-result
          (and target-result (r/err? target-result)) target-result

          (and top-result target-result
               (not= (:ok top-result) (:ok target-result)))
          (r/err :patch/conflicting-files
                 {:file (:ok top-result)
                  :target-file (:ok target-result)})

          :else
          (r/ok
           (cond-> op
             top-result    (assoc :file (:ok top-result))
             target-result (assoc-in [:target :file] (:ok target-result)))))))))

(defn normalize-patch
  "Normalize every file path in `patch` under `root`, recursing :patch/concat.
   :patch/empty passes through. r/ok patch' | r/err.

   Variants outside `file-op-variants` are passed through untouched when
   `require-file?` is false, and rejected as :patch/unsupported-variant when
   it is true."
  ([root patch] (normalize-patch root patch false))
  ([root patch require-file?]
   (let [variant (:adt/variant patch)]
     (cond
       (= :patch/empty variant)
       (r/ok patch)

       (= :patch/concat variant)
       (loop [remaining (:patches patch)
              normalized []]
         (if-let [child (first remaining)]
           (let [result (normalize-patch root child require-file?)]
             (if (r/err? result)
               result
               (recur (rest remaining) (conj normalized (:ok result)))))
           (r/ok (assoc patch :patches normalized))))

       (contains? file-op-variants variant)
       (normalize-atomic-op root patch require-file?)

       require-file?
       (r/err :patch/unsupported-variant {:variant variant})

       :else
       (r/ok patch)))))

(defn- gone-worktree
  "r/err :patch/gone-worktree when `scope` is the id of a worktree that is
   gone, r/err :patch/gone-worktree-unresolved when the refusal itself cannot
   be resolved (the function lives in this same library, so a failed lookup is
   a broken seam, never a reason to pass the patch through; the same refusal
   when the lookup answers NIL, the var absent), else nil."
  [scope]
  (let [refusal-of (r/rescue ::unresolved
                     (requiring-resolve
                      'hive-carto.cartography.config/gone-worktree-refusal))]
    (if (or (= ::unresolved refusal-of) (nil? refusal-of))
      (r/err :patch/gone-worktree-unresolved
             {:scope scope
              :detail "hive-carto.cartography.config/gone-worktree-refusal did not resolve"})
      (when-let [refusal (refusal-of scope "patch")]
        (r/err :patch/gone-worktree {:scope scope :hint refusal :detail refusal})))))

(defn contain-patch
  "Gate `patch` against `scope`: resolve the scope's canonical root, then
   normalize + contain every path the patch carries.

   r/ok patch' with paths rewritten to canonical absolutes under the root, or
   r/err :patch/outside-scope (and friends) when a path escapes. The id of a
   worktree that is gone is r/err :patch/gone-worktree.

   Any other scope that does not resolve to an existing directory yields the
   patch UNCHANGED with a warning: there is no root to contain against, and
   logical scopes that name no directory are a legitimate caller pattern.
   Containment is therefore only as strong as scope resolution."
  [scope patch]
  (or (gone-worktree scope)
      (let [root (scope->canonical-root scope)]
        (if (r/err? root)
          (do (log/warn "patch-scope: containment skipped, scope resolves to no directory"
                        {:scope scope :reason (:reason root)})
              (r/ok patch))
          (normalize-patch (:ok root) patch false)))))
