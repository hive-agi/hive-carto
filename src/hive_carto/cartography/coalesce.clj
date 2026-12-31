;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.coalesce
  "One run at a time per key, and a request that arrives during a run is
   answered by the next run that STARTS after it, never by one that started
   before it.

   Built for index work (sync) under many agents. Twenty agents that each
   edit a file and call sync on the same scope used to run twenty overlapping
   syncs: each hashed the whole scope, each rescanned the same changed files,
   and they raced each other's hash writes. Serializing them is not enough on
   its own, because the nineteenth waiter would still run a full sync right
   after an identical one finished.

   `run-coalesced!` gives each request a sequence number when it arrives. Under the
   key's lock it compares that number with the sequence the last completed
   run captured when it STARTED. If that run started after the request
   arrived, it saw everything the request could have wanted it to see, so its
   result is returned (`:coalesced? true`). Otherwise the request runs `f`
   itself. A burst of N requests therefore costs at most two runs, and no
   caller is handed a result computed before its own change landed."
  (:import [java.util.concurrent TimeUnit]
           [java.util.concurrent.atomic AtomicLong]
           [java.util.concurrent.locks ReentrantLock]))

(defonce ^:private slots (atom {}))

(defn- slot
  [k]
  (or (get @slots k)
      (get (swap! slots (fn [m]
                          (if (contains? m k)
                            m
                            (assoc m k {:lock      (ReentrantLock. true)
                                        :requested (AtomicLong. 0)
                                        :completed (atom nil)}))))
           k)))

(defn run-coalesced!
  "Run `f` for key `k` under the coalescing contract (see ns docstring).

   opts:
     :wait-ms  how long to wait for an in-flight run of `k` (default 60000);
               past it, throws ex-info tagged :carto/busy
     :reuse?   false to always run `f` (serialized, never coalesced), for a
               request that asks for something a plain run does not do

   -> {:result r :coalesced? bool}. An exception from `f` propagates and is
   never reused by a later caller."
  ([k f] (run-coalesced! k {} f))
  ([k {:keys [wait-ms reuse?] :or {wait-ms 60000 reuse? true}} f]
   (let [{:keys [^ReentrantLock lock ^AtomicLong requested completed]} (slot k)
         arrived (.incrementAndGet requested)]
     (when-not (.tryLock lock (long wait-ms) TimeUnit/MILLISECONDS)
       (throw (ex-info (str "another run for " (pr-str k) " is still in flight after "
                            wait-ms " ms")
                       {:tag :carto/busy :key k :wait-ms wait-ms})))
     (try
       (let [last-run @completed]
         (if (and reuse? last-run (>= (long (:started-seq last-run)) arrived))
           {:result (:result last-run) :coalesced? true}
           (let [started-seq (.get requested)
                 result      (f)]
             (when reuse?
               (reset! completed {:started-seq started-seq :result result}))
             {:result result :coalesced? false})))
       (finally
         (.unlock lock))))))
