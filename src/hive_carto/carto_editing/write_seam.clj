;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.write-seam
  "The one seam every carto `dispatch-sync` caller passes through before it
   dispatches: `ensured` runs `*ensure-write-wiring*`, which re-registers a
   :file/write handler or carto interceptors that a hot reload dropped.

   A leaf namespace on purpose: write paths across apply/, recipes/ and
   handlers/ require it, and the default ensure resolves
   `write-wiring/ensure-registered!` at call time, so requiring this never
   pulls the interceptor registry into a load cycle."
  (:require [hive-spi.log.ports :as log]))

(defn- ensure-registered!
  "Default ensure: the live `write-wiring/ensure-registered!`, resolved at
   call time. -> :present | :repaired | :unavailable"
  []
  ((requiring-resolve
    'hive-carto.artisan.carto.apply.interceptors.write-wiring/ensure-registered!)))

(def ^:dynamic *ensure-write-wiring*
  "Seam called before an event core's `dispatch-sync` is used:
   (fn [] -> :present | :repaired | :unavailable). The default re-registers
   a :file/write handler or carto interceptors that a reload dropped. It
   holds the Var, so a reload of `ensure-registered!` takes effect. Tests
   bind a counting stub."
  #'ensure-registered!)

(defn ensured
  "`dispatch` (hive.events/dispatch-sync, or nil when there is no event core)
   after `*ensure-write-wiring*` has run. nil in, nil out, and nothing runs.
   A throwing ensure is logged and `dispatch` is still answered: the caller's
   own refusal handling then sees what the dispatch did."
  [dispatch]
  (when dispatch
    (try (*ensure-write-wiring*)
         (catch Throwable e
           (log/warn "carto write: ensuring :file/write wiring failed:" (ex-message e))))
    dispatch))
