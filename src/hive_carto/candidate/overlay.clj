;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.overlay
  "Disposable working-tree materialization for one candidate transition.

   Contract: snapshot every file the flattened patch addresses, execute the
   ops in order, hand the materialized tree to a caller-supplied body, then
   restore the snapshot — on success, on op failure, and on a thrown body
   alike. A patch whose targets cannot all be resolved to concrete paths is
   REFUSED before any op runs, because an unsnapshotted file cannot be undone.
   Every overlay for one scope shares a fair reentrant lease, so previews cannot
   interleave their snapshots, mutations, and restores.

   Stratified: pure receipt projections, then the narrow effect steps, then
   the port record that sequences them."
  (:require [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-contracts.candidate.world :as world]
            [hive-dsl.result :as r])
  (:import (java.util.concurrent.locks ReentrantLock)))

;;; ---------------------------------------------------------------------------
;;; L0 — pure projections
;;; ---------------------------------------------------------------------------

(def OverlayReceipt
  [:map {:closed true}
   [:overlay/status [:enum :clean :dirty]]
   [:overlay/materialized? :boolean]
   [:overlay/files [:vector [:string {:min 1}]]]
   [:overlay/ops-total nat-int?]
   [:overlay/ops-applied nat-int?]
   [:overlay/rollback-ok? :boolean]
   [:overlay/digest world/Sha256]])

(defn op-path
  "Concrete path one atomic op addresses, or nil when it can only be named
   through a qn the resolver could not place."
  [op resolve-file]
  (let [file (patch/op-file op)]
    (if (and (string? file) (seq file))
      file
      (when-let [qn (patch/op-qn op)]
        (let [resolved (resolve-file qn)]
          (when (and (string? resolved) (seq resolved))
            resolved))))))

(defn touched-files
  "Distinct concrete paths the ops address, in first-appearance order."
  [ops resolve-file]
  (into []
        (comp (map #(op-path % resolve-file))
              (filter (every-pred string? seq))
              (distinct))
        ops))

(defn unresolved-ops
  "Ops whose target could not be placed on disk, by index."
  [ops resolve-file]
  (into []
        (keep-indexed
         (fn [idx op]
           (when-not (op-path op resolve-file)
             {:op/index idx
              :op/variant (:adt/variant op)
              :op/qn (patch/op-qn op)})))
        ops))

(defn receipt
  "Build the overlay receipt. A failed restore is :dirty — the territory
   still carries the preview, and no caller may read that as clean."
  [{:keys [files ops-total ops-applied rollback-ok? materialized?]}]
  (let [base {:overlay/status (if rollback-ok? :clean :dirty)
              :overlay/materialized? (boolean materialized?)
              :overlay/files (vec files)
              :overlay/ops-total (long ops-total)
              :overlay/ops-applied (long ops-applied)
              :overlay/rollback-ok? (boolean rollback-ok?)}]
    (assoc base :overlay/digest (world/sha256 base))))

;;; ---------------------------------------------------------------------------
;;; L1 — narrow effect steps
;;; ---------------------------------------------------------------------------

(defn- execute-ops!
  "Execute ops in order, stopping at the first failure."
  [ops scope]
  (loop [remaining (seq ops)
         applied 0]
    (if-let [op (first remaining)]
      (let [res (r/try-effect* :overlay/op-threw
                               (patch-apply/execute-op! op scope))
            failure (cond
                      (r/err? res) res
                      (r/err? (:ok res)) (:ok res))]
        (if failure
          {:applied applied :error failure :op-index applied}
          (recur (next remaining) (inc applied))))
      {:applied applied})))

(defn- invoke-body
  [body-fn context]
  (let [outcome (r/try-effect* :overlay/body-threw (body-fn context))]
    (if (r/err? outcome)
      outcome
      (let [returned (:ok outcome)]
        (cond
          (r/ok? returned) returned
          (r/err? returned) returned
          :else (r/err :overlay/non-result-body {:returned returned}))))))

(defonce ^:private scope-leases
  (atom {}))

(defn- scope-lease
  [scope]
  (or (get @scope-leases scope)
      (get (swap! scope-leases
                  (fn [leases]
                    (if (contains? leases scope)
                      leases
                      (assoc leases scope (ReentrantLock. true)))))
           scope)))

(defn with-scope-lease
  "Run `f` while holding the shared reentrant lease for `scope`.

   WorkingTreeOverlay uses this around disk materialization. Its observer holds
   the same lease one level farther out, through index and var-image reconform.
   Reentrancy preserves deliberate same-thread nested overlays."
  [scope f]
  (let [^ReentrantLock lease (scope-lease scope)]
    (.lock lease)
    (try
      (f)
      (finally
        (.unlock lease)))))

;;; ---------------------------------------------------------------------------
;;; L2 — port
;;; ---------------------------------------------------------------------------

(defprotocol ICandidateOverlay
  (run-overlay
    [overlay request body-fn]
    "Materialize `request`'s patch, invoke `body-fn` on the materialized tree,
     and always restore. Returns Result carrying :overlay/receipt."))

(defrecord WorkingTreeOverlay [scope resolve-file]
  ICandidateOverlay
  (run-overlay [_ {:overlay/keys [patch]} body-fn]
    (with-scope-lease
      scope
      (fn []
        (let [ops (if (nil? patch) [] (patch/flatten-patch patch))
              unresolved (unresolved-ops ops resolve-file)]
          (cond
            (empty? ops)
            (r/err :overlay/empty-patch {:scope scope})

            (seq unresolved)
            (r/err :overlay/unresolvable-targets
                   {:scope scope :unresolved unresolved})

            :else
            (let [files (touched-files ops resolve-file)]
              ;; The scope lease serializes overlays with each other; the carto
              ;; file locks serialize them with ordinary carto edits, which do
              ;; not take the lease. Held from snapshot to restore, with every
              ;; preview write journaled, so another agent's edit can neither
              ;; land inside the preview nor be erased by its restore.
              (try
                (fg/with-file-locks files
                  (let [journal (fg/new-journal)]
                    (fg/with-guarded-writes journal
                      (let [snapshot (patch-apply/snapshot-files! files)
                            {:keys [applied error op-index]} (execute-ops! ops scope)
                            materialized? (nil? error)
                            body-result (when materialized?
                                          (invoke-body body-fn
                                                       {:overlay/scope scope
                                                        :overlay/files files
                                                        :overlay/ops ops}))
                            rollback-ok? (patch-apply/rollback! snapshot @journal)
                            rcpt (receipt {:files files
                                           :ops-total (count ops)
                                           :ops-applied applied
                                           :rollback-ok? rollback-ok?
                                           :materialized? materialized?})]
                        (cond
                          error
                          (assoc (r/err :overlay/materialization-failed
                                        {:scope scope :op-index op-index :cause error})
                                 :overlay/receipt rcpt)

                          (r/err? body-result)
                          (assoc body-result :overlay/receipt rcpt)

                          :else
                          (r/ok {:overlay/receipt rcpt
                                 :overlay/value (:ok body-result)}))))))
                (catch clojure.lang.ExceptionInfo e
                  (if (fg/locked-error? e)
                    (r/err :carto/file-locked {:scope scope :detail (ex-message e)
                                               :file (:file (ex-data e))})
                    (throw e)))))))))))

(defn working-tree-overlay
  "Overlay over the live working tree of `scope`. `resolve-file` maps a qn to
   its concrete path; it is injected so the overlay never owns index lookup."
  [scope resolve-file]
  (if (ifn? resolve-file)
    (r/ok (->WorkingTreeOverlay scope resolve-file))
    (r/err :overlay/invalid-resolver {:resolve-file resolve-file})))
