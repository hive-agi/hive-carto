;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.reindex
  "Single-file re-index orchestration: route a path to its tier's arm and
   run it under the file's projection lock.

     foreign   a language tier that indexes (`lang.ports/ILangIndex`) claims
               the extension; its unit is the MODULE (`propagation.foreign`).
     clojure   the default: `index-file/index-clojure-file!`, one canonical-id
               row per NAMED form, then (incremental pass) the line reconcile.

   Ports (a map, injected by the propagation façade):

     :foreign-index!  (fn [{:tier :file-path :scope :scan-fn :count-fn
                            :roots-fn}]) -> status map
     :clojure-ports   (fn []) -> the ports map of `index-clojure-file!`"
  (:require [hive-carto.artisan.carto.apply.propagation.index-file :as index-file]
            [hive-carto.carto-editing.projection-lock :as plock]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.lang.tier :as lang-tier]
            [hive-carto.cartography.scan.polyglot.tier-analyzer :as tier-analyzer]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

(defn index-file-unlocked!
  "Synchronously index one file and supersede old carto snippets, without
   the projection lock.

   This is the single-file indexing primitive for operations whose return is a
   sequencing boundary (notably `create-file`): when it returns successfully,
   a following qn operation can resolve the newly-created forms without a full
   project scan. Returns an explicit status map; failures are logged and
   represented as data so a caller cannot mistake a partial create for a fully
   indexed one.

   A whole-file pass that names NO form is reported as `:ok? false`.

   Rows are keyed under the file's owner (`scope-rows/owner-scope`): a file
   inside a linked worktree of the scope's project answers that worktree's
   scope id.

   Leaves the stored content-hash at its pre-mutation value; `codebase-map
   sync` owns that slot and needs the delta to re-index the file."
  [{:keys [file stale-forms scope scan-fn count-fn roots-fn] :as _event}
   {:keys [foreign-index! clojure-ports]}]
  (let [file-path  (str file)
        ;; A file in a linked worktree is keyed under that worktree's own
        ;; scope id, never under the parent a bare-pid scope names
        ;; (CARTO-SCOPE-LEAK).
        project-id (carto-config/owner-scope-of-file scope file-path)
        tier       (when (lang-tier/any-tier?) (lang-tier/tier-for-path file-path))]
    (if (and tier (tier-analyzer/indexes? tier))
      (foreign-index! {:tier tier :file-path file-path :scope scope
                       :scan-fn scan-fn :count-fn count-fn
                       :roots-fn roots-fn})
      (try
        (index-file/index-clojure-file!
         {:file-path file-path :stale-forms stale-forms :project-id project-id}
         (clojure-ports))
        (catch Exception e
          (log/error "Carto single-file indexing failed:" file-path (ex-message e))
          (index-file/failure file-path project-id
                              (str "Single-file indexing failed for " file-path ": "
                                   (ex-message e))))))))

(defn index-file-locked!
  "`index-file-unlocked!` holding FILE's projection lock from its outline
   read to its last snippet write, so its rows are ordered against every
   other re-projection of the file. The lock is reentrant: the post-write
   pass, which already holds it, re-enters. A lock timeout never throws; it
   answers :ok? false with the reason, as any other index failure does."
  [{:keys [file scope] :as event} ports]
  (try
    (plock/with-projection-locks* [(str file)]
      (fn [] (index-file-unlocked! event ports)))
    (catch clojure.lang.ExceptionInfo e
      (if (= :carto/projection-locked (:error (ex-data e)))
        {:ok?             false
         :mode            :single-file
         :file            (str file)
         :scope           (carto-config/resolve-scope-or-pwd scope)
         :forms-indexed   0
         :forms-attempted 0
         :error           (ex-message e)}
        (throw e)))))

(def ^:private Port
  [:fn {:gen/return (constantly nil)} ifn?])

(def ReindexEvent
  [:map
   [:file :any]
   [:stale-forms {:optional true} [:maybe [:sequential :any]]]
   [:scope {:optional true} [:maybe :string]]
   [:scan-fn {:optional true} [:maybe Port]]
   [:count-fn {:optional true} [:maybe Port]]
   [:roots-fn {:optional true} [:maybe Port]]])

(def ReindexStatus
  "Either arm's status map: :single-file or :foreign-module."
  [:map
   [:ok? :boolean]
   [:mode [:enum :single-file :foreign-module]]
   [:file :any]
   [:scope :any]
   [:forms-indexed [:int {:min 0}]]
   [:forms-attempted [:int {:min 0}]]])

(def ReindexPorts
  [:map [:foreign-index! Port] [:clojure-ports Port]])

(m/=> index-file-unlocked! [:=> [:cat ReindexEvent ReindexPorts] ReindexStatus])

(m/=> index-file-locked! [:=> [:cat ReindexEvent ReindexPorts] ReindexStatus])
