;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-progress-view-trifecta-test
  "Contract for `derive-progress-view` — the pure transform that turns
   raw scan-progress counters into a user-facing view
   (:progress-pct / :rate-files-per-sec / :eta-ms / :message).

   Motivation (ling feedback, 2026-04-23): `status` returned only
     {:status :running :files-seen N :files-total M :phase kw}
   forcing lings to mentally compute % / ETA. Derived fields + a
   human-readable message turn the response into something self-
   explanatory.

   Facets:
     - Golden: snapshots the derived map for each representative
       phase (lsp / collect at several ratios / index / kg / hashes
       / done / edge cases).
     - Property: totality + shape predicate over arbitrary snapshots
       with random now-ms offsets.
     - Mutation: broken derive-view variants that must disagree with
       golden so mutation testing kills them."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan.progress-view :as progress-view]))

;; =============================================================================
;; Generators — random but valid progress snapshots with now-ms ≥ phase-start.
;; =============================================================================

(def ^:private gen-phase
  (gen/elements [:lsp :collect :index :kg :hashes :done :unknown
                 :engine-index :engine-nodes :engine-edges]))

(def ^:private gen-progress
  (gen/let [seen  (gen/choose 0 500)
            extra (gen/choose 0 500)
            phase gen-phase
            pstart (gen/choose 0 10000000)]
    {:files-seen       seen
     :files-total      (+ seen extra)
     :phase            phase
     :phase-started-at pstart}))

(def ^:private gen-input
  (gen/let [p  gen-progress
            dt (gen/choose 0 60000)]
    {:progress p
     :now-ms   (+ (:phase-started-at p) dt)}))

(defn- view-shape-ok?
  "Predicate: result is a map with only known keys and a string
   :message. Guards against accidental key leakage from the view."
  [out]
  (and (map? out)
       (string? (:message out))
       (every? #{:phase-elapsed-ms :progress-pct :rate-files-per-sec
                 :eta-ms :message}
               (keys out))))

;; =============================================================================
;; Trifecta — golden + totality + mutation over derive-progress-view.
;; =============================================================================

(deftrifecta derive-progress-view-contract
  hive-carto.cartography.scan.progress-view/derive-progress-view
  {:golden-path "test/golden/cartography/scan-progress-view.edn"
   :cases
   {:lsp-early            {:progress {:files-seen 0 :files-total 0
                                      :phase :lsp :phase-started-at 1000}
                           :now-ms 6000}
    :collect-quarter      {:progress {:files-seen 34 :files-total 137
                                      :phase :collect :phase-started-at 1000}
                           :now-ms 11000}
    :collect-half         {:progress {:files-seen 68 :files-total 137
                                      :phase :collect :phase-started-at 1000}
                           :now-ms 15000}
    :collect-nearly-done  {:progress {:files-seen 130 :files-total 137
                                      :phase :collect :phase-started-at 1000}
                           :now-ms 20000}
    :collect-no-total     {:progress {:files-seen 5 :files-total 0
                                      :phase :collect :phase-started-at 1000}
                           :now-ms 3000}
    :collect-zero-elapsed {:progress {:files-seen 5 :files-total 100
                                      :phase :collect :phase-started-at 1000}
                           :now-ms 1000}
    :index-phase          {:progress {:files-seen 137 :files-total 137
                                      :phase :index :phase-started-at 50000}
                           :now-ms 53000}
    :kg-phase             {:progress {:files-seen 137 :files-total 137
                                      :phase :kg :phase-started-at 60000}
                           :now-ms 62500}
    :hashes-phase         {:progress {:files-seen 137 :files-total 137
                                      :phase :hashes :phase-started-at 70000}
                           :now-ms 71200}
    :done-phase           {:progress {:files-seen 137 :files-total 137
                                      :phase :done :phase-started-at 80000}
                           :now-ms 80500}
    :missing-phase-start  {:progress {:files-seen 5 :files-total 100
                                      :phase :collect}
                           :now-ms 5000}
    ;; The polyglot tier's three engine reads. They carry no file counters —
    ;; the engine reports a graph, not a file cursor — so elapsed is the only
    ;; thing a watcher gets, and it is the thing that matters for a stall.
    :engine-index-phase   {:progress {:files-seen 0 :files-total 0
                                      :phase :engine-index
                                      :phase-started-at 1000}
                           :now-ms 91000}
    :engine-nodes-phase   {:progress {:files-seen 0 :files-total 0
                                      :phase :engine-nodes
                                      :phase-started-at 91000}
                           :now-ms 133000}
    :engine-edges-phase   {:progress {:files-seen 0 :files-total 0
                                      :phase :engine-edges
                                      :phase-started-at 133000}
                           :now-ms 142300}}
   :gen           gen-input
   :pred          view-shape-ok?
   :property-type :pred
   :num-tests     200
   :mutations
   [["always-empty"  (fn [_] {})]
    ["drop-message"  (fn [input]
                       (dissoc (progress-view/derive-progress-view input) :message))]
    ["swap-seen-total"
     (fn [{:keys [progress now-ms]}]
       (let [{:keys [files-seen files-total]} progress]
         (progress-view/derive-progress-view
           {:progress (assoc progress
                             :files-seen files-total
                             :files-total files-seen)
            :now-ms   now-ms})))]
    ["wrong-rate"
     (fn [input]
       (let [v (progress-view/derive-progress-view input)]
         (cond-> v
           (:rate-files-per-sec v) (assoc :rate-files-per-sec 99.9))))]
    ["static-message"
     (fn [input]
       (assoc (progress-view/derive-progress-view input) :message "running"))]]})
