;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.history.process
  "IGitRunner over a git child process, bounded by a timeout."
  (:require [clojure.string :as str]
            [hive-carto.git.history.port :as port]
            [hive-dsl.result :as r])
  (:import (java.io File)
           (java.util.concurrent TimeUnit)))

(def default-timeout-ms 20000)

(defn- run [dir argv timeout-ms]
  (let [pb   (doto (ProcessBuilder. ^java.util.List (into ["git" "-C" dir] argv))
               (.directory (File. ^String dir)))
        proc (.start pb)
        out  (future (slurp (.getInputStream proc)))
        err  (future (slurp (.getErrorStream proc)))]
    (if (.waitFor proc (long timeout-ms) TimeUnit/MILLISECONDS)
      (let [exit (.exitValue proc)]
        (if (zero? exit)
          (r/ok @out)
          (r/err :history/git-failed {:exit exit :stderr (str/trim (str @err))})))
      (do (.destroyForcibly proc)
          (r/err :history/git-timeout {:timeout-ms timeout-ms})))))

(defrecord ProcessGit [timeout-ms]
  port/IGitRunner
  (run-git [_ dir argv]
    (r/bind (r/try-effect* :history/git-unavailable (run dir argv timeout-ms))
            identity)))

(defn ->process-git
  ([] (->ProcessGit default-timeout-ms))
  ([timeout-ms] (->ProcessGit timeout-ms)))
