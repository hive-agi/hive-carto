;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.interceptors.write-wiring
  "Write-time guarantee that :file/write has its handler and the carto
   interceptors: a write path calls `ensure-registered!` before it dispatches."
  (:require [hive-carto.artisan.carto.apply.interceptors :as interceptors]
            [hive-carto.artisan.carto.apply.interceptors.registry :as registry]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

(defonce ^:private ensure-lock (Object.))

(defn registration-ports
  "The live ports `ensure-registered!` reads: the event core's handler check
   and chain lookup, and `interceptors/register-interceptors!`. A port is nil
   when the event core is not on the classpath."
  []
  {:registered?  (bridges/try-resolve 'hive.events/event-registered?)
   :interceptors (bridges/try-resolve 'hive.events/get-interceptors)
   :register!    #'interceptors/register-interceptors!})

(def Ports
  "The ports `ensure-registered!` reads; any of them nil when the event core
   is not on the classpath."
  [:map
   [:registered? [:maybe ifn?]]
   [:interceptors [:maybe ifn?]]
   [:register! [:maybe ifn?]]])

(m/=> registration-ports [:=> [:cat] Ports])

(defn ensure-registered!
  "Make sure :file/write has its handler and the carto interceptors before a
   write is dispatched; re-run `register-interceptors!` (which re-registers
   the carto-editing events too) when either is missing.

   Ports default to `registration-ports`; see `registry/registration-gap`
   for :registered? and :interceptors. Serialised, and the gap is re-checked
   under the lock, so concurrent writers repair once.

   -> :present     nothing was missing
      :repaired    something was missing and was registered again
      :unavailable a port is nil (no event core): nothing is checked"
  ([] (ensure-registered! (registration-ports)))
  ([{:keys [registered? interceptors register!] :as ports}]
   (cond
     (not (and registered? interceptors register!)) :unavailable
     (nil? (registry/registration-gap ports))      :present
     :else
     (locking ensure-lock
       (if-let [gap (registry/registration-gap ports)]
         (do (log/warn "carto-interceptors: :file/write wiring missing (" gap
                       ") before a write; registering it again")
             (register!)
             :repaired)
         :present)))))

(m/=> ensure-registered!
  [:function
   [:=> [:cat] [:enum :present :repaired :unavailable]]
   [:=> [:cat Ports] [:enum :present :repaired :unavailable]]])
