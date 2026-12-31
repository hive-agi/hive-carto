;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.history.port
  "One effect for `carto history`: run git with an argv in a checkout.")

(defprotocol IGitRunner
  (run-git [this dir argv]
    "Result of git's stdout as a string, or an error Result
     (:history/git-failed with :exit and :stderr, :history/git-unavailable)."))
