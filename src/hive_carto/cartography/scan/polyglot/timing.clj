;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.timing
  "Cross-cutting: how long each phase of a polyglot scan took.

   A DECORATOR on IPolyglotAnalyzer, not a measurement threaded through the
   pipeline. The port is already the seam every provider read crosses, so one
   record times every present and future analyzer, the CPPB collectors stay
   pure of measurement, and no promoter has to carry a stopwatch through its
   accumulator to reach the report.

   Elapsed time accumulates rather than overwrites: a port method called twice
   should read as the total spent in it, never as the last call alone."
  (:require [hive-carto.cartography.scan.polyglot.ports :as ports]
            [malli.core :as m]))

(defn ms-since
  "Milliseconds elapsed since a `System/nanoTime` reading, to 2 decimals."
  [t0]
  (/ (Math/round (/ (- (System/nanoTime) (long t0)) 10000.0)) 100.0))

(defn timed
  "Run `thunk`; answer `[value elapsed-ms]`. Effects only through `thunk`."
  [thunk]
  (let [t0 (System/nanoTime)
        v  (thunk)]
    [v (ms-since t0)]))

(defn record!
  "Run `thunk`, ADD its elapsed ms to `k` in the `elapsed` atom, answer its
   value. The value passes through untouched so this composes as a wrapper.

   The 4-arity reports ENTRY into `k` through `report-fn` before running, so
   one phase vocabulary drives both the elapsed map and the progress trace: a
   phase cannot be timed under one name and reported under another. A nil
   `report-fn` reduces this to the 3-arity, and a reporter that throws must
   not fail the scan it is only describing."
  ([elapsed k thunk] (record! elapsed k nil thunk))
  ([elapsed k report-fn thunk]
   (when report-fn
     (try (report-fn k) (catch Throwable _ nil)))
   (let [[v ms] (timed thunk)]
     (swap! elapsed update k (fnil + 0.0) ms)
     v)))

(defrecord TimedAnalyzer [inner elapsed report-fn]
  ports/IPolyglotAnalyzer
  (-provider-id [_] (ports/-provider-id inner))
  (-available? [_] (ports/-available? inner))
  (-row-spec [_] (ports/-row-spec inner))
  (-ensure-index! [_ project-dir opts]
    (record! elapsed :index-ms report-fn #(ports/-ensure-index! inner project-dir opts)))
  (-nodes [_ handle]
    (record! elapsed :nodes-ms report-fn #(ports/-nodes inner handle)))
  (-edges [_ handle]
    (record! elapsed :edges-ms report-fn #(ports/-edges inner handle))))

(defn ->timed
  "Wrap an analyzer so every port read is timed, and — given a `report-fn` —
   announced as it is entered. Idempotent: wrapping a TimedAnalyzer answers it
   unchanged, so a caller that already times cannot be double-counted by one
   further down.

   Idempotence keeps the FIRST reporter. A wrapper that replaced it would let
   an inner caller silently redirect progress the outer one is publishing."
  ([analyzer] (->timed analyzer nil))
  ([analyzer report-fn]
   (if (instance? TimedAnalyzer analyzer)
     analyzer
     (->TimedAnalyzer analyzer (atom {}) report-fn))))

(defn snapshot
  "The elapsed map recorded so far, or `{}` for an untimed analyzer."
  [analyzer]
  (if (instance? TimedAnalyzer analyzer)
    @(:elapsed analyzer)
    {}))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> ms-since [:=> [:cat :any] number?])

(m/=> timed [:=> [:cat ifn?] [:tuple :any number?]])

(m/=> record!
      [:function
       [:=> [:cat :any :keyword ifn?] :any]
       [:=> [:cat :any :keyword [:maybe ifn?] ifn?] :any]])

(m/=> ->timed
      [:function
       [:=> [:cat [:fn ports/analyzer?]] [:fn ports/analyzer?]]
       [:=> [:cat [:fn ports/analyzer?] [:maybe ifn?]] [:fn ports/analyzer?]]])

(m/=> snapshot [:=> [:cat :any] [:map-of :keyword number?]])
