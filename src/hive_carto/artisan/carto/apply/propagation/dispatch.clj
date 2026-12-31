;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.dispatch
  "Direct dispatch of a carto propagation event, for use outside the event
   system: through hive.events when its core is present (after the
   write-wiring seam has run), else straight to the handler. Registers
   nothing: `carto-editing.events/register-events!` is the one registrar."
  (:require [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.carto-editing.write-seam :as write-seam]
            [hive-dsl.result :refer [guard]]
            [malli.core :as m]))

(defn- event-dispatch
  "hive.events/dispatch-sync after the write-wiring seam has run, or nil
   when the event core is absent."
  []
  (write-seam/ensured (common/resolve-fn 'hive.events/dispatch-sync)))

(defn dispatch!
  "Dispatch [`event-id` `event-data`] on the bus, or call `handler` with
   `event-data` directly when the event core is unavailable or the dispatch
   throws (the event system may not have the handler registered yet)."
  [event-id handler event-data]
  (if-let [dispatch (event-dispatch)]
    (guard Exception (handler event-data)
      (dispatch [event-id event-data]))
    (handler event-data)))

(m/=> dispatch! [:=> [:cat :keyword [:fn {:gen/return (constantly nil)} ifn?] :map] :any])
