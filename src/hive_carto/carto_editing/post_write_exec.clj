;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.post-write-exec
  "Elastic execution for the post-write pass (design 20261217161513-1c5b1c7b,
   items 5 and 6): a virtual thread per pass (hive-weave `io-executor`), gates
   on the finite resources a pass touches, and a group-commit KG writer.

   The thread is no longer the scarce thing, so there is no queue limit and no
   rejection. What is finite is gated:
     :kg      the KG writer (datalevin has one writer per environment)
     :journal the action-log transactor (owed-marker clear, settled outcome)
     :index   the single-file index leg (kondo analysis is CPU bound, then
              the embedder), about the core count
   Sizes come from `config/post-write-sizes`; `*sizes*` and `*gates*` are the
   test ports (bindings, never redefinition).

   Group commit: a KG leg is queued, and whoever holds a :kg permit is the
   leader: it waits up to :group-ms, drains the queue and re-projects every
   queued file of one scope in ONE `reproject!` call. N small transacts become
   one; added latency is bounded by the ceiling."
  (:require [hive-dsl.result :as r]
            [hive-weave.gate :as gate]
            [hive-weave.pool :as pool]
            [hive-carto.cartography.config :as config])
  (:import [java.util.concurrent ExecutorService LinkedBlockingQueue]))

(defonce ^:private default-sizes
  (delay (config/post-write-sizes)))

(def ^:dynamic *sizes*
  "nil, or a sizes map overriding `config/post-write-sizes` (see there)."
  nil)

(defn sizes
  "The sizes in force: `*sizes*` merged over the configured ones."
  []
  (merge @default-sizes *sizes*))

(defn make-gates
  "Fresh gates for SIZES: {:kg :journal :index} hive-weave gates."
  [{:keys [kg-permits journal-permits index-permits gate-timeout-ms]}]
  {:kg      (gate/gate {:name "carto-post-write-kg" :permits kg-permits
                        :timeout-ms gate-timeout-ms})
   :journal (gate/gate {:name "carto-post-write-journal" :permits journal-permits
                        :timeout-ms gate-timeout-ms})
   :index   (gate/gate {:name "carto-post-write-index" :permits index-permits
                        :timeout-ms gate-timeout-ms})})

(defonce ^:private default-gates
  (delay (make-gates @default-sizes)))

(def ^:dynamic *gates*
  "nil, or a {:kg :journal :index} gate map replacing the process gates."
  nil)

(defn gates
  "The gate map in force."
  []
  (or *gates* @default-gates))

(defn with-gate*
  "Call F holding one permit of gate ID (:kg, :journal or :index). Throws
   ex-info when no permit is granted within the gate's timeout."
  [id f]
  (gate/gate-run! (get (gates) id) f))

(defonce ^:private executor
  (delay (pool/io-executor {:name "carto-post-write"})))

(defn submit!
  "Run F on its own virtual thread (bindings conveyed). -> Future. Never
   rejects for load: there is no queue limit to hit."
  [f]
  (pool/submit! ^ExecutorService @executor f))

;; =============================================================================
;; Group-commit KG writer
;; =============================================================================

(defonce ^:private kg-queue
  (LinkedBlockingQueue.))

(defn- drain!
  "Take every queued KG request."
  []
  (let [out (java.util.ArrayList.)]
    (.drainTo ^LinkedBlockingQueue kg-queue out)
    (vec out)))

(defn- run-group!
  "Re-project one scope's REQUESTS (all naming the same port REPROJECT!) in
   one call, delivering the call's Result to every request."
  [[reproject! scope] requests]
  (let [files  (vec (distinct (mapcat :files requests)))
        result (r/try-effect* :post-write/reprojection-failed
                 (reproject! files scope))]
    (doseq [{:keys [p]} requests] (deliver p {:result result :files files}))))

(defn- lead!
  "As leader: wait the group ceiling, drain the queue and run each
   (port, scope) group. A throw is delivered to every drained request of its
   group, never lost."
  []
  (let [ms (long (or (:group-ms (sizes)) 0))]
    (when (pos? ms) (Thread/sleep ms))
    (let [requests (drain!)]
      (doseq [[k group] (group-by (juxt :reproject! :scope) requests)]
        (try (run-group! k group)
             (catch Throwable t
               (let [err (r/err :post-write/reprojection-failed
                                {:message (or (ex-message t) (str t))})]
                 (doseq [{:keys [p]} group] (deliver p {:result err}))))))
      (count requests))))

(defn kg-leg!
  "Re-project FILES of SCOPE through REPROJECT! (fn [files scope]) under the
   :kg gate, batched with every other KG leg queued within the group ceiling.
   -> {:result Result-of-the-report :files [files of the group]}."
  [reproject! files scope]
  (let [p (promise)]
    (.add ^LinkedBlockingQueue kg-queue {:files (vec files) :scope scope :p p
                                         :reproject! reproject!})
    (loop []
      (if (realized? p)
        @p
        (do (with-gate* :kg (fn [] (when-not (realized? p) (lead!))))
            (recur))))))
