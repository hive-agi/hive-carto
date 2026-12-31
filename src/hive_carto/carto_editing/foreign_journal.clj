;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.foreign-journal
  "Journal a landed foreign-tier transaction (Go, Rust: any tier behind
   `ILangCheck`) in the Action Algebra log, so `action_head` advances and
   `action_undo` restores the files.

   The foreign path writes through the tier's `IWorkspace`, not through
   `patch-apply`, so there is no CartoPatch to invert. The commit carries the
   byte-exact pre-images (`originals`) as its snapshot, the hashes of the bytes
   the transaction left as its post-images, and an Action naming the verb and
   its qn: undo then takes the same snapshot-restore path a raw splice does,
   and refuses to overwrite a file edited since.

   `action-of` and `post-images` are pure. `journal!` is the one effect, and
   goes through `*record!*`, read at CALL time, so a test drives it with a
   binding instead of a redefinition. It never throws: a journal that failed
   is reported, because the files are already kept and the gates passed.

   A journaled foreign commit owes no Clojure KG re-projection: the tier has
   already re-indexed its own files, and the Clojure scanner must not be
   pointed at them (`:skip-reprojection?`)."
  (:require [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.carto-editing.file-guard :as fg]))

(def ^:dynamic *record!*
  "Journal port, (fn [action snapshot files ctx]) -> Result. Holds the Var, not
   its current function value, so hot reload and test bindings reach every
   call."
  #'commit/record-snapshot-action!)

(defn action-of
  "The Action a foreign transaction is journaled under. PURE.

   A rename is `:action/rename-symbol` on its qn, carrying `:new-name`; any
   other transaction is `:action/foreign-refactor-tx` anchored on the first op
   qn (nil for an imports-only transaction), with every op row under `:ops` and
   the touched `:files`. `:language` names the tier and `:foreign? true` marks
   the commit as one no CartoPatch can replay."
  [{:keys [command language qn new-name ops files]}]
  (let [rows     (mapv #(select-keys % [:op :qn :file]) ops)
        first-qn (or qn (some :qn rows))]
    (if (= "rename-symbol" command)
      {:adt/type :Action :adt/variant :action/rename-symbol
       :qn first-qn :new-name new-name
       :language language :foreign? true :files (vec (sort files))}
      {:adt/type :Action :adt/variant :action/foreign-refactor-tx
       :qn first-qn :command command
       :language language :foreign? true
       :ops rows :files (vec (sort files))})))

(defn post-images
  "{canonical-path sha256} of the bytes a transaction left on disk, from its
   planned `files` ({path content}). The shape `rollback-report!` checks before
   restoring a file. PURE apart from path canonicalisation."
  [files]
  (into {} (map (fn [[path content]]
                  [(fg/canonical-path path) (fg/content-hash content)]))
        files))

(defn journal!
  "Append an ActionCommit for the transaction that wrote `files` ({path content}
   as planned) over `originals` ({path pre-image}), under `action` (see
   `action-of`), in scope `scope`. Answers `{:journaled? true :commit-id id}`,
   or `{:journaled? false :journal-error msg}`; never throws."
  [{:keys [action files originals scope]}]
  (try
    (let [paths (vec (sort (keys files)))
          res   (*record!* action (select-keys originals paths) paths
                           {:scope scope
                            :post-images (post-images files)
                            :skip-reprojection? true})]
      (if (r/ok? res)
        {:journaled? true :commit-id (get-in res [:ok :commit-id])}
        {:journaled? false :journal-error (pr-str res)}))
    (catch Throwable t
      {:journaled? false :journal-error (str (or (ex-message t) t))})))
