;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.findings
  "Finding diff + FindingSink port for the scheduled detector sweep.

   L1 pure  : finding-key, diff-findings — previous key set + current rows
              -> the NEW rows (top-N by confidence) and the next key set.
   L2 port  : FindingSink — where new findings go (kanban adapter, digest).
              Default is a no-op; an adapter installs itself via set-sink!."
  (:require [hive-spi.log.ports :as log]))

;; =============================================================================
;; L1 — pure diff
;; =============================================================================

(def default-top-n
  "Cap on new findings handed to the sink per detector per sweep."
  5)

(defn finding-key
  "Identity of one detector row: [detector-key qn file line]."
  [detector-kw row]
  [(some-> detector-kw name) (:qn row) (:file row) (:line row)])

(defn diff-findings
  "Pure. `previous` is the key set seen at the last COMPLETE run of
   `detector-kw` (nil when there was none). Returns
   {:new [rows...] :seen #{keys...} :baseline? bool}.

   A first run (previous nil) is a baseline: it records the keys and
   reports nothing, so existing debt never floods the board. Later runs
   report rows whose key was absent last time, highest confidence first,
   capped at `top-n`."
  [detector-kw previous rows top-n]
  (let [rows (filterv map? rows)
        seen (into #{} (map #(finding-key detector-kw %)) rows)]
    (if (nil? previous)
      {:new [] :seen seen :baseline? true}
      {:new       (->> rows
                       (remove #(contains? previous (finding-key detector-kw %)))
                       (sort-by #(- (double (or (:confidence %) 0.0))))
                       (take (max 0 (long top-n)))
                       vec)
       :seen      seen
       :baseline? false})))

;; =============================================================================
;; L2 — FindingSink port
;; =============================================================================

(defprotocol FindingSink
  (accept-findings! [sink batch]
    "Receive `batch` = {:scope str :detector kw :findings [rows...]}.
     Only called with a non-empty :findings vector."))

(def noop-sink
  "Default sink: drops every batch."
  (reify FindingSink
    (accept-findings! [_ _] nil)))

(defonce ^:private sink (atom noop-sink))

(defn set-sink!
  "Install `s` (a FindingSink) as the process sink; nil restores the no-op."
  [s]
  (reset! sink (or s noop-sink)))

(defn current-sink
  "The installed FindingSink."
  []
  @sink)

(defn emit!
  "Hand a non-empty batch to the installed sink. A sink failure is logged
   and swallowed: a broken adapter must not stop the sweep."
  [batch]
  (when (seq (:findings batch))
    (try
      (accept-findings! @sink batch)
      (catch Throwable t
        (log/debug t "finding sink failed" (:detector batch) (:scope batch))))))
