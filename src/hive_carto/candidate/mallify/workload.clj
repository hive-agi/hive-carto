;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.workload
  "The workload PORT of the mallify driver: how target vars get exercised so
   their calls can be observed.

   `IWorkload` is the seam; `ExplicitWorkload` is the thunk-driven impl
   (dev/contract_loop parity). Purity gating stays upstream in the caller —
   an impl receives vars the gate already admitted."
  (:require [hive-carto.artisan.action-algebra.infer :as infer]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def Exercised
  "Observed calls per qn, as `with-recording` returns them."
  [:map-of :string [:vector infer/Call]])

(defprotocol IWorkload
  (-exercise! [this vars]
    "Run the workload with every var in `vars` recording its calls.
     Result<{qn [Call ...]}> — ok maps each recorded qn to the calls that
     RETURNED; err carries why the workload could not run."))

(defrecord ExplicitWorkload [thunk opts]
  IWorkload
  (-exercise! [_ vars]
    (infer/with-recording vars thunk opts)))

(defn explicit-workload
  "Workload that exercises targets by invoking `thunk` once.
   `opts` passes through to `infer/with-recording` (:allow-effects?, :budget,
   :effect-set-fn)."
  ([thunk] (explicit-workload thunk {}))
  ([thunk opts] (->ExplicitWorkload thunk (or opts {}))))

(defn exercise!
  "Run `workload` over `vars` through the port. A non-workload is a typed
   refusal, never a reflection error."
  [workload vars]
  (if (satisfies? IWorkload workload)
    (-exercise! workload vars)
    (r/err :mallify/not-a-workload {:got (some-> workload class .getName)})))

(m/=> explicit-workload [:function
                         [:=> [:cat ifn?] [:fn #(satisfies? IWorkload %)]]
                         [:=> [:cat ifn? [:maybe :map]] [:fn #(satisfies? IWorkload %)]]])
(m/=> exercise! [:=> [:cat :any [:sequential :any]] :map])
