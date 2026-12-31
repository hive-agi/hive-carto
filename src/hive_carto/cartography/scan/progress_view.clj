(ns hive-carto.cartography.scan.progress-view)

(declare derive-progress-view phase-message format-rate)

(defn derive-progress-view
  "Pure derivation of user-facing progress fields from a scan-progress
   snapshot and a wall-clock reference. No IO, no clock.

   Input : {:progress {:files-seen :files-total :phase :phase-started-at
                       :embed-batch :embed-batches :embed-forms
                       :chunks-done :chunks-total :forms-indexed}
            :now-ms   long}
   Output: {:phase-elapsed-ms N       ; when phase-started-at is known
            :progress-pct P           ; 0-100, only when files-total > 0
            :rate-files-per-sec R     ; during :collect, positive seen+elapsed
            :eta-ms E                 ; when rate is known and seen < total
            :embedding {...}          ; batch/chunk counters, once embedding began
            :message  string          ; always present (best-effort)}

   Fields whose inputs are absent are omitted (except :message, which
   always fires). Rate is rounded to 1 decimal for stable output."
  [{prog :progress now-ms :now-ms}]
  (let [{:keys [files-seen files-total phase phase-started-at
                queue-position queue-total throttle-wait-max-ms]} prog
        seen    (or files-seen 0)
        total   (or files-total 0)
        elapsed (when (and now-ms phase-started-at
                           (>= now-ms phase-started-at))
                  (- now-ms phase-started-at))
        pct     (when (pos? total)
                  (int (* 100.0 (/ (double seen) total))))
        rate    (when (and (= phase :collect) elapsed (pos? elapsed) (pos? seen))
                  (let [r (/ seen (/ elapsed 1000.0))]
                    (/ (Math/round (* 10.0 r)) 10.0)))
        eta-ms  (when (and rate (pos? rate) (> total seen))
                  (long (* 1000.0 (/ (- total seen) rate))))
        throttle-remaining (when (and (= phase :throttled) throttle-wait-max-ms elapsed)
                             (max 0 (- throttle-wait-max-ms elapsed)))
        embedding (not-empty (select-keys prog [:embed-batch :embed-batches :embed-forms
                                                :chunks-done :chunks-total :forms-indexed]))
        base    (cond-> {}
                  elapsed            (assoc :phase-elapsed-ms elapsed)
                  pct                (assoc :progress-pct pct)
                  rate               (assoc :rate-files-per-sec rate)
                  eta-ms             (assoc :eta-ms eta-ms)
                  throttle-remaining (assoc :throttle-remaining-ms throttle-remaining)
                  embedding          (assoc :embedding embedding)
                  queue-position     (assoc :queue-position queue-position)
                  queue-total        (assoc :queue-total queue-total))
        msg-ctx (merge base embedding
                       (select-keys prog [:files-seen :files-total
                                          :queue-position :queue-total
                                          :heap-pct]))]
    (assoc base :message (phase-message phase msg-ctx))))

(defn phase-message
  "Render a short human-readable status line for a given phase + derived
   view. Used as the :message field of derive-progress-view output."
  [phase {:keys [files-seen files-total progress-pct rate-files-per-sec
                 eta-ms phase-elapsed-ms queue-position queue-total heap-pct
                 throttle-remaining-ms embed-batch embed-batches embed-forms
                 chunks-done chunks-total]}]
  (let [elapsed-s (when phase-elapsed-ms (quot phase-elapsed-ms 1000))
        with-elapsed (fn [label]
                       (if elapsed-s
                         (str label " (" elapsed-s "s elapsed)")
                         label))]
    (case phase
      :queued  (if (and queue-position queue-total)
                 (format "queued: position %d/%d" (int queue-position) (int queue-total))
                 (with-elapsed "queued"))
      :starting (with-elapsed "starting: claimed by a worker, preparing the scan")
      :throttled (with-elapsed
                   (let [base (if heap-pct
                                (format "throttled: waiting for heap (%d%%)" (int heap-pct))
                                "throttled: waiting for heap")]
                     (if throttle-remaining-ms
                       (str base "; auto-proceeds in ~" (quot throttle-remaining-ms 1000) "s")
                       base)))
      :lsp     (with-elapsed "lsp: resolving project index")
      :analysis (with-elapsed (str "analysis: " (or files-total 0)
                                   " files enumerated, building call graph"))
      :engine-index (with-elapsed "engine: building the provider index")
      :engine-nodes (with-elapsed "engine: reading definitions")
      :engine-edges (with-elapsed "engine: reading relations")
      :collect (if (and progress-pct rate-files-per-sec eta-ms)
                 (format "collect: %d/%d files (%d%%), %s f/s, ETA ~%ds"
                         (int (or files-seen 0))
                         (int (or files-total 0))
                         (int progress-pct)
                         (format-rate rate-files-per-sec)
                         (quot eta-ms 1000))
                 (with-elapsed (str "collect: " (or files-seen 0) " files seen")))
      :embedding (with-elapsed
                   (str "embedding: batch " (or embed-batch "?") "/" (or embed-batches "?")
                        (when embed-forms (str " (" embed-forms " forms)"))
                        ", chunks " (or chunks-done 0) "/" (or chunks-total "?")
                        ", " (or files-seen 0) "/" (or files-total 0) " files parsed"))
      :index   (with-elapsed "index: embedding forms")
      :kg      (with-elapsed "kg: writing edges")
      :hashes  (with-elapsed "hashes: storing content hashes")
      :done    "done"
      (with-elapsed (name (or phase :unknown))))))

(defn format-rate
  "Format a files/sec rate to 1 decimal place for stable golden output."
  [rate]
  (format "%.1f" (double rate)))
