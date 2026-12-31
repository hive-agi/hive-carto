;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-batch-loop-test
  "Contract for `scan-project-core*` — the bounded-batch scan loop with all IO
   injected. Proves: (1) counts aggregate correctly across batches; (2) the
   batched embed is observationally identical to a single-pass embed when no
   abort occurs (the cross-file edge-resolution invariant — all-ids must be
   COMPLETE before the edge phase); (3) a :hard mem-check gracefully aborts to
   a PARTIAL result + flag (never throws); (4) :soft throttles and continues;
   (5) the ids-xform hook feeds the edge phase (scan-files! combined-ids path).

   Uses fresh injected stubs per test (no shared state) — deftest + defspec
   rather than golden, because the loop consumes a stateful pull-batch-fn."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.scan :as scan]))

;; ---------------------------------------------------------------------------
;; Stub builders — every dep is a pure, deterministic injectable.
;; ---------------------------------------------------------------------------

(defn- batches-from
  "Split a seq of file-keys into {:entries {k 1} :errors []} batches of size b,
   exposed as a stateful pull-batch-fn (drains an atom)."
  [file-keys b]
  (let [chunks (atom (partition-all (max 1 b) file-keys))]
    (fn []
      (when-let [chunk (first @chunks)]
        (swap! chunks rest)
        {:entries (into {} (map (fn [k] [k 1])) chunk) :errors []}))))

(defn- embed-stub [entries]
  (into {} (map (fn [[k _]] [(name k) (str "id-" (name k))])) entries))

(defn- count-edges-collector [ids] (mapv (fn [_] :edge) (range (count ids))))
(defn- echo-writer [edges] {:committed (count edges) :requested (count edges)})

(defn- base-deps [pull mem-check]
  {:pull-batch-fn    pull
   :embed-fn         embed-stub
   :mem-check-fn     mem-check
   :collect-call-fn  count-edges-collector
   :collect-proto-fn (fn [ids] (if (seq ids) [:p] []))   ; 1 proto edge iff any ids
   :collect-mxo-fn   (fn [_] [])
   :write-edges-fn   echo-writer
   :n-batches        99})

(def ^:private ok-check (constantly {:level :ok :snapshot {} :heap-pct 10}))

;; ---------------------------------------------------------------------------
;; Unit cases
;; ---------------------------------------------------------------------------

(deftest ok-aggregation
  (testing "counts sum across batches; collect-errors captured; not aborted"
    (let [pull (let [bs (atom [{:entries {:a 1} :errors []}
                               {:entries {:b 1} :errors ["e1"]}
                               {:entries {:c 1} :errors []}])]
                 (fn [] (when-let [x (first @bs)] (swap! bs rest) x)))
          r    (scan/scan-project-core* (base-deps pull ok-check))]
      (is (= 3 (count (:all-ids r))))
      (is (= {"a" "id-a" "b" "id-b" "c" "id-c"} (:all-ids r)))
      (is (= 3 (:call-edges r)))        ; one edge per id
      (is (= 1 (:proto-edges r)))
      (is (= 0 (:macroexp-edges r)))
      (is (= 4 (:edge-count r)))        ; 3 call + 1 proto + 0 mxo committed
      (is (= ["e1"] (:collect-errors r)))
      (is (false? (:aborted? r))))))

(deftest hard-abort-is-partial-not-throw
  (testing ":hard at batch 2/3 → partial all-ids (batches 1-2), flagged, no throw"
    (let [n (atom 0)
          mem-check (fn [_] (swap! n inc)
                      (if (>= @n 2)
                        {:level :hard :snapshot {} :heap-pct 95}
                        {:level :ok :snapshot {} :heap-pct 50}))
          pull (batches-from [:a :b :c :d] 1)
          r    (scan/scan-project-core* (assoc (base-deps pull mem-check) :n-batches 4))]
      (is (map? r))
      (is (true? (:aborted? r)))
      (is (= [2 4] (:aborted-at r)))    ; aborted after embedding batch 2 of 4
      (is (= 2 (count (:all-ids r))))   ; only batches 1-2 embedded
      (is (= 95 (:heap-pct r)))
      ;; edge phase still ran against the partial all-ids
      (is (= 2 (:call-edges r))))))

(deftest soft-throttles-and-continues
  (testing ":soft fires throttle-fn but does not abort"
    (let [throttled (atom 0)
          mem-check (let [n (atom 0)]
                      (fn [_] (if (zero? @n) (do (swap! n inc) {:level :soft :snapshot {} :heap-pct 82})
                                  {:level :ok :snapshot {} :heap-pct 50})))
          pull (batches-from [:a :b :c] 1)
          r    (scan/scan-project-core*
                 (assoc (base-deps pull mem-check)
                        :throttle-fn (fn [] (swap! throttled inc))))]
      (is (false? (:aborted? r)))
      (is (= 3 (count (:all-ids r))))
      (is (pos? @throttled)))))

(deftest empty-scope-returns-zeros
  (testing "no batches → empty all-ids, zero edges, not aborted"
    (let [r (scan/scan-project-core* (base-deps (constantly nil) ok-check))]
      (is (= {} (:all-ids r)))
      (is (= 0 (:edge-count r)))
      (is (false? (:aborted? r))))))

(deftest ids-xform-feeds-edge-phase
  (testing "edge collectors see (ids-xform all-ids), not raw all-ids"
    (let [pull (batches-from [:a] 1)
          seen (atom nil)
          r    (scan/scan-project-core*
                 (assoc (base-deps pull ok-check)
                        :ids-xform-fn (fn [ids] (assoc ids "EXTRA" "id-extra"))
                        :collect-call-fn (fn [ids] (reset! seen ids) (count-edges-collector ids))))]
      (is (contains? @seen "EXTRA"))            ; xform applied before collect
      (is (= 1 (count (:all-ids r))))           ; :snippets unaffected by xform
      (is (= 2 (:call-edges r))))))             ; a + EXTRA

(deftest collect-edn-fn-counted-and-folded
  (testing ":collect-edn-fn output is written, surfaced as :edn-edges, folded into :edge-count"
    (let [pull (batches-from [:a :b] 1)
          r    (scan/scan-project-core*
                 (assoc (base-deps pull ok-check)
                        :collect-edn-fn (fn [_ids] [:e1 :e2 :e3])))]  ; 3 edn edges
      (is (= 3 (:edn-edges r)))
      (is (= 6 (:edge-count r))))))              ; 2 call + 1 proto + 0 mxo + 3 edn

(deftest collect-edn-fn-defaults-empty-backcompat
  (testing "omitting :collect-edn-fn (existing 3-collector callers) => :edn-edges 0"
    (let [pull (batches-from [:a :b] 1)
          r    (scan/scan-project-core* (base-deps pull ok-check))]
      (is (= 0 (:edn-edges r)))
      (is (= 3 (:edge-count r))))))              ; 2 call + 1 proto + 0 mxo + 0 edn

;; ---------------------------------------------------------------------------
;; Property: batched == single-pass oracle when no abort (constraint D)
;; ---------------------------------------------------------------------------

(defspec batched-equals-single-pass-when-ok 120
  (prop/for-all [n (gen/choose 0 60)
                 b (gen/choose 1 16)]
    (let [files  (mapv #(keyword (str "f" %)) (range n))
          r      (scan/scan-project-core* (base-deps (batches-from files b) ok-check))
          ;; single-pass oracle: embed ALL files at once
          oracle (embed-stub (into {} (map (fn [k] [k 1])) files))]
      (and (= (set (keys (:all-ids r))) (set (keys oracle)))   ; no files lost across batches
           (= n (count (:all-ids r)))
           (false? (:aborted? r))
           (= n (:call-edges r))                                ; edges resolved against COMPLETE ids
           (= (+ n (if (pos? n) 1 0)) (:edge-count r))))))      ; n call + (1 proto iff any ids)