;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.parser-pool.worker
  "Single parse worker — one go-loop reading jobs off a shared chan,
   calling `nav/outline` per file, and emitting ParseResult on each
   job's reply-ch.

   Why a worker (vs raw `pmap`):
     * keeps namespaces and JIT state warm across files (parser code paths
       stay hot once the first file primes them);
     * provides a stable thread for graceful drain;
     * decouples submission rate from parser throughput via the inbound
       chan's buffer.

   The worker holds no parser handles. rewrite-clj is stateless per call;
   the warmth comes from leaving the JVM/loaded-class graph in place.

   Pure dispatch: `outline-fn` is injected so tests can substitute a
   deterministic stub without touching `nav/outline`."
  (:require [clojure.core.async :as async :refer [<!!]]
            [hive-spi.log.ports :as log]
            [hive-shape.fs.source-exts :as ext]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.parser-pool.job :as job]
            [hive-carto.cartography.scan.tags :as tags]))

;; =============================================================================
;; Per-file collect (mirrors scan/collect-file-entries body, parameterised)
;; =============================================================================

(defn- form-content
  "Compress form body to signature + optional truncated docstring. Pure.
   `signature-fn` decoupled to avoid a hard dep on scan/form->signature
   which lives in a high-level ns; callers inject the canonical fn."
  [signature-fn form]
  (let [sig (signature-fn form)
        ds  (:docstring form)]
    (cond-> sig
      ds (str "\n  ;; " (subs ds 0 (min 100 (count ds)))))))

(defn collect-from-outline
  "Pure: turn an outline result into {qn -> entry-map}. Mirrors
   scan/collect-file-entries but takes the already-computed outline so
   the parser call is hoisted out and can be done by the worker.

   `:file` is optional; when supplied, the dialect keyword
   (`hive-shape.fs.source-exts/dialect-of-path`) is attached to each entry as a
   `lang:<dialect>` tag for per-dialect filtering, and each form's `file:<path>`
   + `line:<n>` tags are emitted for cheap source-location projection
   downstream.

   Qualified names come from `digest/form->qn` — the same contract as
   scan/collect forms->entries (registration forms head-qualified)."
  [{:keys [outline ns-name signature-fn file]}]
  (if-not outline
    {}
    (let [lang (some-> file ext/dialect-of-path)]
      (reduce
       (fn [acc form]
         (if-let [failure (collect/form-name-failure form file ns-name)]
           (do (log/warn "parser-pool/worker: rejecting malformed form name" failure)
               (vary-meta acc update ::collect/form-name-failures
                          (fnil conj []) failure))
           (let [qualified (digest/form->qn ns-name form)
                 form-type (name (or (:type form) :def))
                 vis       (if (:private? form) "private" "public")
                 content   (form-content signature-fn form)
                 tags      (tags/entry-tags {:ns-name   ns-name
                                             :qualified qualified
                                             :form-type form-type
                                             :vis       vis
                                             :lang      lang
                                             :file      file
                                             :line      (:line form)})]
             (assoc acc qualified
                    {:type "snippet" :content content
                     :tags tags :duration "long"}))))
       {}
       (:forms outline)))))

;; =============================================================================
;; Job loop
;; =============================================================================

(defn- emit!
  "Put result on reply-ch and bump counters. `kind` is :ok or :err."
  [counters reply-ch kind result]
  (when counters
    (swap! counters (fn [c]
                      (cond-> (update c :completed inc)
                        (= :err kind) (update :errors inc)))))
  (async/put! reply-ch result))

(defn- run-job!
  "Effect leaf: outline + collect for a single job, then put result on
   reply-ch. Catches all exceptions to keep the worker loop alive."
  [{:keys [outline-fn signature-fn counters] :as _ctx}
   {:keys [file ns-name reply-ch] :as _job}]
  (try
    (let [outline (outline-fn {:file file})]
      (cond
        (nil? outline)
        (emit! counters reply-ch :err
               (job/err {:reason :io
                         :detail (str "Cannot read source: " file)
                         :file file}))

        (:error outline)
        (emit! counters reply-ch :err
               (job/err {:reason :parse
                         :detail (:error outline)
                         :file file}))

        :else
        (let [entries (collect-from-outline
                       {:outline outline :ns-name ns-name
                        :signature-fn signature-fn :file file})]
          (emit! counters reply-ch :ok
                 (job/ok {:entries entries :file file :hash nil})))))
    (catch Exception e
      (log/debug "parser-pool/worker: job failed" {:file file :error (ex-message e)})
      (emit! counters reply-ch :err
             (job/err {:reason :unknown
                       :detail (ex-message e)
                       :file file})))))

;; =============================================================================
;; Public surface
;; =============================================================================

(defn start!
  "Spawn a worker on its OWN thread reading from `in-ch`. Returns a control map:
     {:worker-id int :in-ch ch :stopped? promise}
   `outline-fn`   — fn taking {:file path} → outline-map / nil / {:error str}
   `signature-fn` — fn taking form → string (canonical scan/form->signature)
   The worker exits when `in-ch` closes; `:stopped?` resolves after exit.

   A dedicated thread, never a go-loop: a job reads a file and parses it,
   blocking IO and seconds of CPU. Inside a go block that work runs on
   core.async's small shared dispatch pool, which every go block in the JVM
   depends on, so a scan used to stall unrelated async work (event buses,
   timeouts) for its whole duration."
  [{:keys [worker-id in-ch outline-fn signature-fn counters]}]
  (let [stopped? (promise)
        ctx      {:outline-fn outline-fn :signature-fn signature-fn
                  :counters counters}]
    (async/thread
      (loop []
        (if-let [job (<!! in-ch)]
          (do (run-job! ctx job)
              (recur))
          (deliver stopped? :done))))
    {:worker-id worker-id :in-ch in-ch :stopped? stopped?}))

(defn await-stop!
  "Block up to `timeout-ms` for worker exit. Returns true if worker stopped,
   false on timeout. Idempotent."
  [{:keys [stopped?]} timeout-ms]
  (let [v (deref stopped? timeout-ms ::timeout)]
    (not= v ::timeout)))
