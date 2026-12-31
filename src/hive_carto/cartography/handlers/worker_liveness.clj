;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.worker-liveness
  "Verdict and recovery for a CLAIMED scan whose worker stopped reporting.

   The far side of `scan-state/queue-stale?`. A queued job whose dispatch died
   times out on silence; a job already claimed (`:claimed` or `:running`) had
   no such reading, so a worker that died after the claim left a row that
   reported `:running` forever and that `cancel` could only clear, never
   recover.

   Depends on nothing in this codebase. `scan-state` requires this namespace
   and passes its own atom and persistence port in, so the transition is a CAS
   on an injected atom and testable without the KG.")

(def claimed-statuses
  "Statuses of a scan whose queue claim has been taken by a worker."
  #{:claimed :running})

(defn worker-silent-ms
  "How long the worker owning a claimed `state` has been silent, in ms, or nil
   when the state is not claimed or never carried a worker heartbeat."
  [state now-ms]
  (let [seen (:worker-seen-at state)]
    (when (and (claimed-statuses (:status state)) (number? seen))
      (max 0 (- now-ms seen)))))

(defn worker-dead?
  "True when the worker owning a CLAIMED or RUNNING `state` has stopped
   reporting for that state's own `:queue-timeout-ms` (or `default-timeout-ms`
   when the state carries none).

   Only a state that CARRIES `:worker-seen-at` is judged. A path that seeds
   `:running` without a dispatch heartbeat (legacy seed, polyglot leg) offers
   no evidence of liveness either way, and reading its missing field as
   silence would kill every scan that outlives the timeout.

   Pure: `now-ms` is supplied by the caller."
  [state now-ms default-timeout-ms]
  (let [silent  (worker-silent-ms state now-ms)
        timeout (or (:queue-timeout-ms state) default-timeout-ms)]
    (boolean (and (number? silent) (number? timeout) (>= silent timeout)))))

(defn terminal-state
  "The terminal state a dead worker's claim is moved to. `:cancel` tombstones
   it as `:cancelled` (an operator asked); anything else fails it as `:error`
   (the watchdog found it). Both keep the scan identity and say how long the
   worker had been silent, so a late finalize from a resurrected worker can be
   told apart from the scan that replaced it."
  [state now-ms mode]
  (let [silent (worker-silent-ms state now-ms)]
    (case mode
      :cancel (assoc state
                     :status :cancelled
                     :cancelled-at now-ms
                     :finished-at now-ms
                     :worker-silent-ms silent)
      (assoc state
             :status :error
             :error "Scan worker stopped reporting after claiming the scan"
             :finished-at now-ms
             :worker-silent-ms silent))))

(defn reap-dead-worker!*
  "Atomically move a dead worker's claim to a terminal state, or leave
   everything untouched. Returns `{:reaped? true :state s}` or
   `{:reaped? false :reason r}` with `r` one of `:missing`, `:superseded`,
   `:not-dead`.

   `scan-id` is the identity the caller means (nil: whatever owns the slot).
   A different identity is `:superseded` and is never touched, so a stale
   caller cannot reap a newer dispatch. `mode` is `:cancel` or `:recover`, see
   `terminal-state`. `persist!` is `(fn [project-id state])` and runs only for
   the CAS winner."
  [state* persist! project-id scan-id now-ms default-timeout-ms mode]
  (loop []
    (let [snapshot @state*
          state    (get snapshot project-id)]
      (cond
        (nil? state)
        {:reaped? false :reason :missing}

        (and scan-id (not= scan-id (:scan-id state)))
        {:reaped? false :reason :superseded :state state}

        (not (worker-dead? state now-ms default-timeout-ms))
        {:reaped? false :reason :not-dead :state state}

        :else
        (let [terminal (terminal-state state now-ms mode)]
          (if (compare-and-set! state* snapshot (assoc snapshot project-id terminal))
            (do (persist! project-id terminal)
                {:reaped? true :state terminal})
            (recur)))))))
