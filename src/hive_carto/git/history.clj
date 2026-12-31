;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.history
  "Boundary facade for `carto history`: validate a HistoryQuery, run the git
   it means through the IGitRunner port, and parse the answer.

   The runner is `*runner*`, read at CALL time, so a test binds a recording
   stub instead of redefining a var."
  (:require [hive-carto.git.history.domain :as domain]
            [hive-carto.git.history.port :as port]
            [hive-carto.git.history.process :as process]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def ^:dynamic *runner*
  "The IGitRunner every history query goes through."
  (process/->process-git))

(defn history
  "Result of the summarized commits answering `query` in checkout `repo`."
  [repo query]
  (or (domain/query-problem query)
      (r/let-ok [out (port/run-git *runner* repo (domain/log-argv query))]
        (r/ok (domain/summarize query
                                (domain/parse-log out (get-in query [:range :file])))))))

(m/=> history [:=> [:cat :string domain/HistoryQuery] :map])
