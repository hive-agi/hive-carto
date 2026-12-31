;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.admin
  "Operator-facing scan-state admin handlers: cancel + reset-scope.
   Thin boundary over scan-state's clear/hydrate ops."
  (:require [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.handlers.common :refer [text-result]]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.scan.cutoff :as scan-cutoff]))

(defn handle-cancel
  "Cancel a pending scan by durable identity. Queued work becomes a
   `:cancelled` tombstone, so a captured worker thunk cannot claim it later.
   A supplied `:scan-id` is an ABA guard: it never cancels a newer dispatch.

   Already-running/orphan states keep the historical clear behaviour; this
   command cannot interrupt code that has passed the queue-claim boundary.

   Params:
     :scope   — project-id (default: hive-mcp)
     :scan-id — optional expected queue identity"
  [{:keys [scope scan-id]}]
  (let [[bucket-pid prior] (sstate/hydrate-scope-bucket! scope)
        project-id (or bucket-pid (carto-config/resolve-scope-or-pwd scope))
        expected-id (or scan-id (:scan-id prior))
        cancelled   (sstate/cancel-queued! project-id expected-id)
        pending?    (#{:queued :scheduled} (:status prior))
        terminal-cancel? (= :cancelled (:status prior))
        clear?      (and (not (:cancelled? cancelled))
                         (not pending?)
                         (not terminal-cancel?))
        cleared     (when clear? (sstate/clear-scan-state! project-id))
        reason      (:reason cancelled)]
    (text-result
     {:command      "cancel"
      :scope        project-id
      :scan-id      expected-id
      :prior-status (when prior (name (:status prior)))
      :cancelled    (boolean (:cancelled? cancelled))
      :cleared      (boolean (:cleared cleared))
      :reason       (name (if terminal-cancel? :already-cancelled reason))
      :message      (cond
                      (:cancelled? cancelled)
                      (str "Queued scan cancelled for " project-id)

                      terminal-cancel?
                      (str "Scan already cancelled for " project-id)

                      (and pending? (= :superseded reason))
                      (str "Scan id no longer owns queue for " project-id)

                      (:cleared cleared)
                      (str "Scan-state cleared for " project-id
                           (when prior (str " (was :" (name (:status prior)) ")")))

                      :else
                      (str "No scan-state to cancel for " project-id))})))

(defn handle-reset-scope
  "Hard reset for a scope: equivalent to cancel today, but semantically
   distinct — used when an operator wants the scope wiped regardless of
   prior state, including stuck :running rows that survived a restart.

   Same retract+dissoc as handle-cancel — the divergence will matter once
   a heartbeat layer lands and `cancel` can signal the live future while
   `reset-scope` keeps its current force-clear semantics.

   Params:
     :scope — project-id (default: hive-mcp)"
  [{:keys [scope]}]
  (let [[bucket-pid prior] (sstate/hydrate-scope-bucket! scope)
        project-id (or bucket-pid (carto-config/resolve-scope-or-pwd scope))
        cleared    (sstate/clear-scan-state! project-id)
        _          (scan-cutoff/forget-project! project-id)]
    (text-result {:command     "reset-scope"
                  :scope       project-id
                  :prior-status (when prior (name (:status prior)))
                  :cleared     (:cleared cleared)
                  :message     (str "Scope " project-id " reset"
                                    (when prior (str " (was :" (name (:status prior)) ")")))})))
