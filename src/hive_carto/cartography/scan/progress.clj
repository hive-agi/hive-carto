;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.progress
  "L4 live per-project scan progress state.

   The scan pipeline takes 30s+ on mid-size projects (hive-knowledge ~31s for
   137 files). The status handler otherwise reports only {status, elapsed-ms}
   while :running, which forces callers to poll blindly with no sense of
   whether the scan is 10% or 90% done. `scan-progress` exposes per-project
   counters + phase + phase-started-at so `handle-status` can merge a live
   snapshot into its response and `derive-progress-view` (scan.progress-view,
   L0) can compute pct/rate/ETA without calling the clock itself.

   Shape: {project-id {:files-seen N :files-total M :phase kw
                       :phase-started-at ms}}
   Phases: :lsp :collect :index :kg :hashes :done (mirror scan-project! stages).

   Self-contained L4: the only collaborators are the `scan-progress` atom (intra)
   and `System/currentTimeMillis`. reset-progress!/set-phase!/tick-files-seen!
   are the scan-loop write surface (the future IProgressSink @ step 22);
   mark-queued!/mark-throttled! serve different clients (handler / admission
   poll) and `progress` is the read query — all kept public by ISP.")

(defonce ^:private scan-progress
  (atom {}))

(defn reset-progress!
  "Initialise the progress slot for a project at the start of a scan.
   Stamps :phase-started-at so derive-progress-view can compute
   :phase-elapsed-ms without invoking the clock itself.

   Public: scan-loop write surface (scan.progress-view reads the slot; scan
   facade re-exports)."
  [project-id files-total]
  (swap! scan-progress assoc project-id
         {:files-seen       0
          :files-total      files-total
          :phase            :collect
          :phase-started-at (System/currentTimeMillis)}))

(defn mark-queued!
  "Reset the progress slot to a :queued state. Public so handle-scan can
   wipe stale prior-scan state when seeding multiple scopes — without
   this, queued scopes show the previous scan's :done snapshot until
   their turn comes around to call `reset-progress!`.

   `position` (1-based) and `total` are surfaced via `progress` so
   `derive-progress-view` can render \"queued 4/35\"."
  [project-id position total]
  (swap! scan-progress assoc project-id
         {:files-seen       0
          :files-total      0
          :phase            :queued
          :queue-position   position
          :queue-total      total
          :phase-started-at (System/currentTimeMillis)}))

(defn set-phase!
  "Transition the progress slot to a new phase, preserving counters.
   Re-stamps :phase-started-at so per-phase elapsed timing resets at
   each transition — the derived :phase-elapsed-ms reflects time in
   the current phase, not total scan elapsed.

   Public: scan-loop write surface (scan facade re-exports)."
  [project-id phase]
  (swap! scan-progress update project-id
         (fn [m] (assoc (or m {})
                        :phase            phase
                        :phase-started-at (System/currentTimeMillis)))))

(defn mark-started!
  "Stamp the slot of a scan that a worker has CLAIMED but whose pipeline has
   not reported a phase yet (`:starting`). Without it a claimed scan kept the
   `:queued` slot `mark-queued!` wrote at dispatch until (and, on a route
   that never resets the slot, forever after) the pipeline's first write, so
   a running scan rendered as `queued: position 1/1` with zero files, the
   same payload as a queue nobody ever claimed. CARTO-SCAN-PHASE-STUCK-QUEUED."
  [project-id]
  (swap! scan-progress assoc project-id
         {:files-seen       0
          :files-total      0
          :phase            :starting
          :phase-started-at (System/currentTimeMillis)}))

(defn begin-embedding!
  "Enter the `:embedding` phase for file-batch `batch` of `batches` (`forms`
   collected forms), keeping every counter. Embedding runs inside the collect
   loop, one call per file batch, and is where a scan spends its time on a
   contended embedder; a distinct phase plus a batch/chunk counter makes that
   time attributable from outside the JVM instead of reading as a stall."
  [project-id batch batches forms]
  (swap! scan-progress update project-id
         (fn [m] (assoc (or m {:files-seen 0 :files-total 0})
                        :phase            :embedding
                        :embed-batch      batch
                        :embed-batches    batches
                        :embed-forms      forms
                        :phase-started-at (System/currentTimeMillis)))))

(defn plan-chunks!
  "Add `n` planned embed chunks to the running chunk total. Called once per
   batch by the dedupe pipeline after hits are split from misses: only misses
   are chunked and embedded."
  [project-id n]
  (swap! scan-progress update project-id
         (fn [m] (update (or m {}) :chunks-total (fnil + 0) n))))

(defn tick-chunk!
  "Count one embed chunk of `entries` forms as indexed."
  [project-id entries]
  (swap! scan-progress update project-id
         (fn [m] (-> (or m {})
                     (update :chunks-done (fnil inc 0))
                     (update :forms-indexed (fnil + 0) entries)))))

(defn mark-throttled!
  "Stamp a transient `:throttled` waiting state for project-id with the current
   heap percentage and the admission `wait-max-ms` deadline budget. Idempotent
   across the admission poll loop: when already throttled, preserves
   `:phase-started-at` so the derived `:phase-elapsed-ms` reflects the TOTAL
   throttle wait, not the time since the last 250ms poll; preserves a previously
   stamped `:throttle-wait-max-ms` when called without one. Public so the
   handler ns can call it."
  ([project-id heap-pct] (mark-throttled! project-id heap-pct nil))
  ([project-id heap-pct wait-max-ms]
   (swap! scan-progress update project-id
          (fn [m]
            (let [m        (or m {})
                  already? (= :throttled (:phase m))]
              (assoc m
                     :phase                :throttled
                     :heap-pct             heap-pct
                     :throttle-wait-max-ms (or wait-max-ms (:throttle-wait-max-ms m))
                     :phase-started-at     (if already?
                                             (:phase-started-at m)
                                             (System/currentTimeMillis))))))))

(defn tick-files-seen!
  "Increment the files-seen counter by one during :collect.

   Public: scan-loop write surface (scan facade re-exports)."
  [project-id]
  (swap! scan-progress update project-id
         (fn [m] (update (or m {:files-seen 0 :phase :collect}) :files-seen (fnil inc 0)))))

(defn progress
  "Return the live scan-progress snapshot for project-id, or nil if no
   scan has run for this project in the current JVM. Shape:
     {:files-seen N :files-total M :phase kw :phase-started-at ms}

   Consumed by the status handler to surface live progress while the
   scan future is still running. Not persisted — resets on JVM restart."
  [project-id]
  (get @scan-progress project-id))
