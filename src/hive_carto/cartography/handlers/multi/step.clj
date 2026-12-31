;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi.step
  "One op -> one OpRow. The unit every strategy is built from.

   Total by construction: a refused ref, a refusing handler and a THROWING
   handler all become a row with `:ok? false`. Nothing here can end a batch."
  (:require [hive-carto.carto-editing.write-stage :as stage]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.multi.envelope :as envelope]
            [hive-carto.cartography.handlers.multi.ports :as ports]
            [hive-carto.cartography.handlers.multi.ref :as ref]))

(defn- elapsed-ms [t0]
  (long (/ (- (System/nanoTime) t0) 1000000)))

(defn run-one
  "Dispatch one NormalizedOp through `dispatcher` and shape its OpRow.

   `shared` is merged UNDER the op's own params. `prior` is the rows collected
   so far, supplying ref values; a ref that cannot resolve fails the op WITHOUT
   dispatching it.

   `:select` is an instruction to this layer, not a param of the command: it is
   stripped before dispatch (a command with a CLOSED param schema would refuse
   it) and carried on the row for `multi.project` to apply at report time. The
   row's `:result` therefore stays FULL here, which is what later `$ref`s read."
  [dispatcher shared {:keys [command canonical params id]} i prior]
  (let [merged   (merge shared params)
        resolved (ref/resolve-in merged prior)
        select   (:select merged)
        row      (cond-> {:i i :command canonical}
                   id     (assoc :id id)
                   select (assoc :select select))]
    (if-let [err (:error resolved)]
      (assoc row :ok? false :ms 0 :error err)
      (let [t0   (System/nanoTime)
            resp (try
                   (stage/timed* :dispatch
                     #(if (and (map? %) (:isError %)) :error :ok)
                     #(ports/dispatch dispatcher (-> (:params resolved)
                                                     (dissoc :select)
                                                     (assoc :command command))))
                   (catch Exception e
                     (common/error-result (str command " failed: " (ex-message e)))))
            {:keys [result ok?]} (stage/timed :decode (envelope/decode resp))]
        (assoc row :ok? ok? :ms (elapsed-ms t0) :result result)))))
