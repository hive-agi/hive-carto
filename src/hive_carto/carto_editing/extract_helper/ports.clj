;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.extract-helper.ports
  "Effect ports for shared-helper extraction."
  (:require [clojure.java.io :as io]
            [hive-carto.carto-editing.patch-apply :as patch-apply]))

(defprotocol TargetFileState
  "Resolve target-file state before pure patch compilation."
  (target-file-exists? [state target-file]
    "Return whether target-file exists."))

(defrecord JvmTargetFileState []
  TargetFileState
  (target-file-exists? [_ target-file]
    (.exists (io/file target-file))))

(defn default-target-file-state []
  (->JvmTargetFileState))

(defprotocol PatchTransaction
  "Commit a complete CartoPatch as one rollback-capable transaction."
  (commit-patch! [transaction patch options]
    "Return hive-dsl Result from atomic patch execution."))

(defrecord AtomicPatchTransaction []
  PatchTransaction
  (commit-patch! [_ patch options]
    (patch-apply/apply-patch! patch options)))

(defn default-patch-transaction []
  (->AtomicPatchTransaction))
