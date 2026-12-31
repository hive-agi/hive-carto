;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.parser-pool.job
  "ParseJob / ParseResult ADTs for the warm parser pool.

   Jobs flow worker-bound; results return on a per-job reply channel
   so submitters can fan-in without coordinating completion order.

   Pure data — no IO, no channel construction here. Channel lives on
   the job itself; the worker only reads/writes it."
  (:require [hive-dsl.adt :refer [defadt]]))

;; =============================================================================
;; ParseJob — work item dispatched to a worker
;; =============================================================================

(defadt ParseJob
  "A single file-parse request.
     :file       absolute path of the .clj/.cljc/.cljs/.cljel file to outline
     :ns-name    namespace string (LSP-resolved); workers don't re-derive
     :request-id uuid for tracing across pool boundary
     :reply-ch   core.async chan that will receive a single ParseResult"
  [:job/parse {:file string? :ns-name string? :request-id any? :reply-ch any?}])

(defn ->job
  "Construct a :job/parse instance. `reply-ch` must be a core.async chan."
  [file ns-name request-id reply-ch]
  (parse-job :job/parse {:file file :ns-name ns-name
                         :request-id request-id :reply-ch reply-ch}))

;; =============================================================================
;; ParseResult — outcome returned via reply-ch
;; =============================================================================

(defadt ParseResult
  "Outline outcome.
     :ok    {:entries qualified-name->entry-map, :file path, :hash sha256}
     :err   {:reason kw, :detail str, :file path}"
  [:result/ok  {:entries map?  :file string? :hash any?}]
  [:result/err {:reason keyword? :detail string? :file string?}])

(defn ok
  "Success result."
  [{:keys [entries file hash]}]
  (parse-result :result/ok {:entries entries :file file :hash hash}))

(defn err
  "Failure result. :reason categorises (`:io` `:parse` `:timeout` `:unknown`)."
  [{:keys [reason detail file]}]
  (parse-result :result/err
                {:reason  (or reason :unknown)
                 :detail  (or detail "")
                 :file    (or file "")}))

(defn ok?  [result] (= :result/ok  (:adt/variant result)))
(defn err? [result] (= :result/err (:adt/variant result)))
