;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.cbm-pool
  "Idle codebase-memory-mcp sessions kept across scans, per binary.

   A scan checks a session out on its first engine call and returns it on
   release, so the next scan skips the engine boot. Two concurrent scans
   never share a session: the second one opens its own. A session idle for
   longer than `idle-ms` is closed by the reaper. A returned session that
   has failed is closed, never pooled."
  (:require [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.cbm-session :as session]
            [hive-dsl.result :as r]))

(def idle-ms
  "How long a returned session may sit unused before the reaper closes it."
  (* 5 60 1000))

(def ^:private engine-died
  "Errors that mean the engine process is gone, not that the request failed."
  #{:cbm/session-closed :cbm/session-io})

(defonce ^{:doc "binary -> [{:caller caller :idle-since ms}], most recent last."}
  pools
  (atom {}))

(defn checkout!
  "A live idle caller for `binary` from `pool`, or `(fresh)` when there is
   none. -> caller. Closed callers found on the way are dropped."
  [pool binary fresh]
  (locking pool
    (let [live (filterv #(not ((:closed? (:caller %)))) (get @pool binary))]
      (if-let [e (peek live)]
        (do (swap! pool assoc binary (pop live))
            (:caller e))
        (fresh)))))

(defn checkin!
  "Return `caller` to `pool` under `binary` at `now`, or close it when it
   has failed. -> :pooled | :closed."
  [pool binary caller now]
  (if ((:closed? caller))
    (do ((:close! caller)) :closed)
    (locking pool
      (swap! pool update binary (fnil conj []) {:caller caller :idle-since now})
      :pooled)))

(defn reap-idle!
  "Close every pooled caller idle since before `now - max-idle-ms`. -> count
   closed."
  [pool now max-idle-ms]
  (let [stale? #(< (:idle-since %) (- now max-idle-ms))
        gone   (locking pool
                 (let [old @pool]
                   (reset! pool (into {} (map (fn [[b es]] [b (filterv (complement stale?) es)])) old))
                   (into [] (comp (mapcat val) (filter stale?)) old)))]
    (doseq [e gone] ((:close! (:caller e))))
    (count gone)))

(defonce ^:private reaper
  (delay
    (doto (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
           (reify java.util.concurrent.ThreadFactory
             (newThread [_ r]
               (doto (Thread. ^Runnable r "carto-cbm-pool-reaper") (.setDaemon true)))))
      (.scheduleWithFixedDelay
       ^Runnable (fn [] (r/rescue-log "carto/cbm-pool reap" 0
                                      (reap-idle! pools (System/currentTimeMillis) idle-ms)))
       60 60 java.util.concurrent.TimeUnit/SECONDS))))

(defn make-pooled-analyzer
  "A CbmSessionAnalyzer whose session comes from `:pool` (default the
   process pool) on its first engine call and goes back on `:close!`.
   Options as `cbm-session/make-session-analyzer`, plus `:pool`. The
   analyzer's `:close!` is idempotent; a call after it answers
   `:cbm/session-closed`. A call that finds a REUSED session dead (the
   engine exited while idle) is retried once on a fresh session."
  ([] (make-pooled-analyzer {}))
  ([{:keys [binary open! exec-fn json-read json-write timeout-ms exclude-exts pool]}]
   (let [binary (or binary cbm/default-binary)
         pool   (or pool (do @reaper pools))
         fresh  #(session/make-caller
                  {:open!      (or open! (fn [] (session/open-process-transport! binary)))
                   :json-read  (or json-read @#'cbm/json-reader)
                   :json-write (or json-write @#'cbm/json-writer)
                   :timeout-ms timeout-ms})
         held   (atom nil)
         done?  (atom false)
         take!  (fn []
                  (or @held
                      (let [opened (atom false)
                            c      (checkout! pool binary #(do (reset! opened true) (fresh)))]
                        (reset! held (assoc c ::reused? (not @opened))))))
         call   (fn [tool args]
                  (if @done?
                    {:error :cbm/session-closed :message "analyzer released"}
                    (let [c   (take!)
                          res ((:call c) tool args)]
                      (if (and (::reused? c) (contains? engine-died (:error res)))
                        ((:call (reset! held (assoc (fresh) ::reused? false))) tool args)
                        res))))
         close! (fn []
                  (when (compare-and-set! done? false true)
                    (when-let [c @held]
                      (checkin! pool binary (dissoc c ::reused?) (System/currentTimeMillis)))))]
     (session/->CbmSessionAnalyzer binary call close!
                                   (or exec-fn cbm/default-exec!)
                                   (when (seq exclude-exts) (set exclude-exts))))))
