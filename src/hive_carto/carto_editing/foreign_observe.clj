;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.foreign-observe
  "A foreign-tier commit bracketed by what observes it: the operation facts of
   its lifecycle, and the ActionCommit that makes it undoable.

   `observe-commit!` takes the commit function as an argument (the boundary,
   `handlers.foreign-tx`, owns the write and the gates), so this namespace
   never reaches back into it. Facts go through `ops/emit!`, which never
   throws; the journal (`foreign-journal/journal!`) never throws either, so
   observing cannot change the answer of the transaction it observes.

   The ActionCommit is appended only after a SUCCESSFUL commit: a failed or
   rolled-back transaction leaves the files as they were and so leaves the
   log as it was."
  (:require [hive-carto.carto-editing.foreign-journal :as journal]
            [hive-carto.carto-editing.foreign-op-facts :as facts]
            [hive-carto.carto-editing.operation-events :as ops]
            [hive-carto.cartography.lang.ports :as ports]))

(defn- journal-report
  "The journal leg of a successful commit: the ActionCommit appended for the
   files the transaction wrote. `:journal-meta` of the commit args is the
   boundary's `{:qn :new-name}` naming what the Action is about; the tier
   names its language."
  [context plan originals {:keys [tier pid files journal-meta]}]
  (journal/journal!
   {:action    (journal/action-of (assoc journal-meta
                                         :command  (:op/command context)
                                         :language (ports/language tier)
                                         :ops      (:ops plan)
                                         :files    (keys files)))
    :files     files
    :originals originals
    :scope     pid}))

(defn observe-commit!
  "Run `commit-fn` on `commit-args`, bracketed by the operation facts of its
   lifecycle: started once the pre-images are held, a `:verify` stage once the
   files are written and the gates are about to run, then completed, or failed
   and rolled back.

   On success, and only then, an ActionCommit is appended (`journal-report`)
   and its `:journaled?` and `:commit-id` (or `:journal-error`) join the
   answer. `commit-args` carries `:journal-meta` for the Action. Answers the
   `commit-fn` report."
  [commit-fn context plan forms originals commit-args]
  (let [intent (facts/intent-payload plan forms)
        _      (ops/emit! [(ops/started-fact context
                                             (assoc intent :snapshot (ops/snapshot-refs originals)))])
        report (commit-fn (assoc commit-args
                                 :on-verify #(ops/emit! [(ops/stage-fact context :verify
                                                                         (select-keys intent [:paths :forms]))])))
        report (cond-> report
                 (:ok? report)
                 (merge (journal-report context plan originals commit-args)))]
    (ops/emit! (facts/closing-facts context {:report report :plan plan
                                             :originals originals :intent intent}))
    report))
