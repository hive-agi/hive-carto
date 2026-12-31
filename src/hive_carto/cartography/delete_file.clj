;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.delete-file
  "Whole-FILE delete for carto: remove a source file from disk (git-aware) AND
   reap its carto snippet entries + KG form nodes/edges, so a deleted symbol
   stops resolving (no tombstone with content:null / file:null lingering).

   carto had only a form-level delete; removing a whole dead file forced a
   `git rm` outside carto, after which the file's form nodes lingered as
   tombstones polluting callers/definition queries.

   Strata:
     - pure core: `file-entry-ids` (which snippet ids belong to the file),
       `deletion-method` (git-rm vs fs-delete).
     - effectful orchestrator `delete-file!`: all IO (store/kg/shell) is
       injected via a `:deps` map so the core is unit-testable; guarded by
       `:i-mean-it` (per an earlier design decision) — default is dry-run."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.vectordb-facade :as vectordb]
            [hive-carto.cartography.param-coerce :as param-coerce]
            [hive-carto.cartography.staleness.stat-cache :as stat-cache]
            [hive-carto.cartography.scan.cutoff :as scan-cutoff]))

;; =============================================================================
;; Pure core
;; =============================================================================

(defn file-entry-ids
  "Set of entry :id whose `file:` tag equals `file` (exact match). Pure."
  [entries file]
  (into #{}
        (comp (filter (fn [e]
                        (some #(and (string? %) (= % (str "file:" file)))
                              (:tags e))))
              (keep :id))
        entries))

(defn deletion-method
  "Pure classifier: :git-rm when the file is tracked in a git work-tree,
   else :fs-delete. Inputs are booleans probed by the orchestrator."
  [{:keys [git-repo? tracked?]}]
  (if (and git-repo? tracked?) :git-rm :fs-delete))

;; =============================================================================
;; Effectful probes (injectable)
;; =============================================================================

(defn- git-tracked?
  "True when `file` is a tracked path inside a git work-tree. Never throws."
  [file]
  (r/rescue false
    (let [dir (.getParent (io/file file))
          {:keys [exit]} (shell/sh "git" "-C" (str dir)
                                   "ls-files" "--error-unmatch" (str file))]
      (zero? exit))))

(defn- git-repo?
  "True when `file`'s directory is inside a git work-tree. Never throws."
  [file]
  (r/rescue false
    (let [dir (.getParent (io/file file))
          {:keys [exit out]} (shell/sh "git" "-C" (str dir)
                                       "rev-parse" "--is-inside-work-tree")]
      (and (zero? exit) (= "true" (str/trim (str out)))))))

(defn- git-rm!
  "git rm -f the file (removes from disk + index). Returns {:ok bool :out str}."
  [file]
  (r/rescue {:ok false :out "git rm failed"}
    (let [dir (.getParent (io/file file))
          {:keys [exit out err]} (shell/sh "git" "-C" (str dir) "rm" "-f" (str file))]
      {:ok (zero? exit) :out (str/trim (str out err))})))

(defn- fs-delete!
  "Delete the file off disk. Returns {:ok bool}."
  [file]
  (r/rescue {:ok false}
    {:ok (io/delete-file file true)}))

;; =============================================================================
;; Store / KG reap (injectable)
;; =============================================================================

(defn- resolve-fn [sym] (r/rescue nil (requiring-resolve sym)))

(defn- query-file-entries*
  "Snippet entries carrying the file: tag, scoped to project-id: every one of
   them (`:limit :all`, paged), projected to the :id and :tags that
   `file-entry-ids` reads."
  [file project-id]
  (when-let [q (resolve-fn 'hive-carto.cartography.vectordb-facade/query-entries)]
    (r/rescue []
      (or (seq (q :tags ["carto" (str "file:" file)]
                  :project-id project-id
                  :limit :all
                  :output-fields ["id" "tags"]))
          []))))

(defn- delete-entry-ids*
  "Delete identified carto entries through the registered store.

   On a store-level throw returns the summary shape with the CAUSE attached:
   :failed [{:error :delete-failed :message .. :form ..}]. `r/rescue` parks
   the cause in metadata, which does not survive the MCP JSON boundary."
  [ids]
  (let [result (r/rescue {:requested (count ids)
                          :deleted 0
                          :deleted-ids []
                          :failed []}
                 (vectordb/delete-entries! ids))]
    (if-let [err (:hive-dsl.result/error (meta result))]
      (assoc result :failed [(merge {:error :delete-failed}
                                    (select-keys err [:message :form]))])
      result)))

(defn- retract-edges-incident*
  "Retract every :carto-slot kg-edge whose :kg-edge/from OR :kg-edge/to is one
   of `ids`. Reaps the deleted file's form nodes' edges so they stop resolving."
  [ids]
  (if-not (and (slots/available? :query) (slots/available? :transact!) (seq ids))
    {:retracted 0 :reason (if (seq ids) :kg-conn-unavailable :no-ids)}
    (r/rescue {:retracted 0 :reason :retract-failed}
      (let [id-set (set ids)
            eids   (->> (slots/query :carto
                                     '[:find ?e
                                       :in $ [?id ...]
                                       :where
                                       (or [?e :kg-edge/from ?id]
                                           [?e :kg-edge/to ?id])]
                                     [(vec id-set)])
                        (mapv first)
                        distinct)]
        (doseq [chunk (partition-all 1000 eids)]
          (slots/transact! :carto (mapv #(vector :db/retractEntity %) chunk)))
        {:retracted (count eids)}))))

;; =============================================================================
;; Orchestrator
;; =============================================================================

(def ^:private default-deps
  {:git-repo?      #'git-repo?
   :git-tracked?   #'git-tracked?
   :git-rm!        #'git-rm!
   :fs-delete!     #'fs-delete!
   :query-entries  #'query-file-entries*
   :delete-entries #'delete-entry-ids*
   :retract-edges  #'retract-edges-incident*})

(defn delete-file!
  "Delete `file` from disk (git-aware) + reap its carto entries and KG edges.

   Params: {:file str (abs) :scope project-id :i-mean-it bool :keep-on-disk bool}
     :i-mean-it    true (or the text \"true\", any case) to APPLY; anything
                   else is a dry-run preview.
     :keep-on-disk true → reap the index only, leave the file (e.g. already
                   git-rm'd, just clear its tombstones).

   `deps` (2-arity) injects IO fns for testing; defaults hit the real store.

   The file's entries include its hash rows (every tier carries the same
   `file:` tag), so the staleness layer's stored-hash snapshot is brought up
   to date after the delete (`stat-cache/note-deleted!`): the deleted hash
   rows are patched out, or every snapshot is dropped when the delete's
   outcome cannot name them. Its early-cutoff checkpoint is dropped too
   (`scan.cutoff/forget-files!`), so identical bytes re-added later project.

   Returns a summary map: {:dry-run? :file :scope :method :entries
                           :store :kg :disk}."
  ([params] (delete-file! params default-deps))
  ([{:keys [file scope i-mean-it keep-on-disk]} deps]
   (let [{:keys [git-repo? git-tracked? git-rm! fs-delete!
                 query-entries delete-entries retract-edges]}
         (merge default-deps deps)
         entries (query-entries file scope)
         ids     (file-entry-ids entries file)
         repo?   (git-repo? file)
         method  (deletion-method {:git-repo? repo? :tracked? (git-tracked? file)})
         base    {:file file :scope scope :method method
                  :entries {:count (count ids)}}]
     (if-not (true? (param-coerce/coerce-scalar :bool i-mean-it))
       (assoc base :dry-run? true
              :next-step "Pass :i-mean-it true to apply (deletes the file + reaps its index).")
       (let [store-result (try (delete-entries ids)
                               (catch Throwable t
                                 (stat-cache/invalidate-stored!)
                                 (throw t)))
             _            (do (stat-cache/note-deleted! scope entries store-result)
                              (scan-cutoff/forget-files! [file]))
             kg           (retract-edges ids)
             disk         (cond keep-on-disk        {:ok true :skipped :keep-on-disk}
                               (= method :git-rm)  (git-rm! file)
                               :else               (fs-delete! file))]
         (log/info "carto/delete-file:" file "method" method
                   "reaped" (count ids) "entries")
         (assoc base :dry-run? false :store store-result :kg kg :disk disk))))))
