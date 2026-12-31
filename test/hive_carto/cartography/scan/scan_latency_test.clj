;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.scan-latency-test
  "CARTO-SCAN-LATENCY. No with-redefs: every
   seam is a port or an injected dep.

   1. scan-files! reports a per-phase :timings breakdown.
   2. An incremental sync never waits on the whole-scope LSP dump beyond its
      timebox; a deferred dump certifies no file. A :stale-dump source-path
      refresh no longer escalates a sync to a full scan when added-file
      detection is trustworthy.
   3. The collect parse runs over a bounded, order-preserving pool.
   4. auto dispatches a sync in the background when its estimate exceeds the
      inline budget."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.auto :as auto]
            [hive-carto.cartography.handlers.sync :as hsync]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.adapters :as scan-adapters]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-carto.cartography.scan.parallel :as parallel]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox])
  (:import [java.util.concurrent.atomic AtomicInteger]))

;; ---------------------------------------------------------------------------
;; 3. bounded parallel parse
;; ---------------------------------------------------------------------------

(deftest bounded-pmap-keeps-order-and-bounds-concurrency
  (let [live (AtomicInteger. 0)
        peak (AtomicInteger. 0)
        f    (fn [x]
               (let [n (.incrementAndGet live)]
                 (loop [] (let [p (.get peak)]
                            (when (and (> n p) (not (.compareAndSet peak p n))) (recur))))
                 (Thread/sleep 20)
                 (.decrementAndGet live)
                 (* x x)))
        xs   (range (+ 8 parallel/min-parallel-items))
        out  (parallel/bounded-pmap 3 f xs)]
    (is (= (mapv #(* % %) xs) out) "input order preserved")
    (is (<= (.get peak) 3) "never more than n in flight")
    (is (> (.get peak) 1) "actually ran in parallel")))

(deftest bounded-pmap-runs-a-small-batch-inline
  (testing "below min-parallel-items no pool is created: every call runs on the caller's thread"
    (let [caller (Thread/currentThread)
          xs     (range (dec parallel/min-parallel-items))
          seen   (parallel/bounded-pmap 8 (fn [_] (Thread/currentThread)) xs)]
      (is (= (count xs) (count seen)))
      (is (every? #(identical? caller %) seen)))))

(deftest default-parallelism-leaves-half-the-cores
  (let [cores (.availableProcessors (Runtime/getRuntime))]
    (is (= (max 1 (quot cores 2)) (parallel/default-parallelism)))))

(deftest bounded-pmap-keeps-a-failure-in-its-slot
  (let [out (parallel/bounded-pmap 4 (fn [x] (if (= x 2) (throw (ex-info "bad" {})) x)) [0 1 2 3])]
    (is (= [0 1 3] (vec (remove parallel/error? out))))
    (is (parallel/error? (nth out 2)))
    (is (= "bad" (ex-message (::parallel/error (nth out 2))))))
  (testing "n<=1 runs inline and still captures"
    (is (parallel/error? (first (parallel/bounded-pmap 1 (fn [_] (throw (Exception. "x"))) [1]))))))

;; ---------------------------------------------------------------------------
;; 2a. kondo-first analysis never waits past its timebox
;; ---------------------------------------------------------------------------

(deftest kondo-answer-skips-the-lsp-dump
  (let [lsp-calls (atom 0)
        r (scan/kondo-first-analysis
           {:kondo-fn (fn [_] {:var-defs [{:name 'a}] :call-graph []})
            :lsp-fn (fn [_] (swap! lsp-calls inc) {:var-defs [] :call-graph []})
            :timeout-ms 50}
           {:files ["/x/a.clj"] :project-root "/x"})]
    (is (zero? @lsp-calls))
    (is (= [{:name 'a}] (:var-defs r)))
    (is (= 0 (get-in r [:analysis-timings :lsp-wait-ms])))
    (is (nil? (:lsp-deferred r)))))

(deftest a-busy-sidecar-is-deferred-not-waited-on
  (let [gate (promise)
        t0   (System/nanoTime)
        r    (scan/kondo-first-analysis
              {:kondo-fn (fn [_] {:error :kondo-unavailable})
               :lsp-fn (fn [_] @gate {:var-defs [{:name 'late}]})
               :timeout-ms 100}
              {:files ["/x/a.clj"] :project-root "/x"})
        ms   (quot (- (System/nanoTime) t0) 1000000)]
    (deliver gate :release)
    (is (= :timeout (:lsp-deferred r)))
    (is (= [] (:var-defs r)))
    (is (< ms 2000) (str "returned after " ms " ms"))
    (is (>= (get-in r [:analysis-timings :lsp-wait-ms]) 90))))

(deftest a-prompt-dump-is-used-when-kondo-cannot-answer
  (let [r (scan/kondo-first-analysis
           {:kondo-fn (fn [_] {:var-defs [] :call-graph []})
            :lsp-fn (fn [_] {:var-defs [{:name 'from-lsp}] :call-graph []})
            :timeout-ms 5000}
           {:files ["/x/a.clj"] :project-root "/x"})]
    (is (= [{:name 'from-lsp}] (:var-defs r)))
    (is (nil? (:lsp-deferred r)))))

;; ---------------------------------------------------------------------------
;; 2b. :stale-dump no longer forces a full scan
;; ---------------------------------------------------------------------------

(deftest stale-dump-escalates-only-without-trusted-added-detection
  (is (nil? (hsync/full-scan-escalation {:changed? false} {:added-detection :ok})))
  (is (nil? (hsync/full-scan-escalation {:changed? true :refreshed :stale-dump}
                                        {:added-detection :ok}))
      "a stale/absent dump does not turn an N-file sync into a full scan")
  (is (= :stale-dump (hsync/full-scan-escalation {:changed? true :refreshed :stale-dump}
                                                 {:added-detection :roots-unresolved})))
  (is (= :config-widened (hsync/full-scan-escalation {:changed? true :refreshed :config-widened}
                                                     {:added-detection :ok})))
  (is (= :config-widened (hsync/full-scan-escalation {:changed? true} {:added-detection :ok}))))

;; ---------------------------------------------------------------------------
;; 1 + 2c + 3 through a real scan-files! over a sandbox
;; ---------------------------------------------------------------------------

(def ^:private project-id "scan-latency")

(def ^:private fixture-tree
  {"deps.edn" "{:paths [\"src\"]}\n"
   "src/fx/a.clj" "(ns fx.a)\n(defn a1 [x] (inc x))\n(defn a2 [x] (a1 x))\n"
   "src/fx/b.clj" "(ns fx.b (:require [fx.a :as a]))\n(defn b1 [] (a/a2 1))\n"
   "src/fx/c.clj" "(ns fx.c)\n(defn c1 [] :c)\n"})

(defn- ports-for [root lsp-data-fn par]
  {:scope-resolver-fn     (fn [_] {:project-id project-id :project-dir root})
   :lsp-data-fn           lsp-data-fn
   :remap-fn              (fn [_ _ _] identity)
   :call-site-usages-fn   (constantly [])
   :outline-provider      (scan-adapters/->StructuralOutlineProvider scan-adapters/get-outline)
   :source-path-sync      (reify ports/ISourcePathSync (-sync-source-paths! [_ _ _] nil))
   :dependency-entries-fn (constantly [])
   :register-grammars-fn  (fn [_] nil)
   :snippet-resolver-fn   (fn [_ _] {})
   :embed-fn              (fn [entries pid]
                            (into {} (map (fn [[qn _]] [qn (digest/generate-entry-id qn pid)])) entries))
   :edge-writer-fn        (fn [edges _] (let [n (count (vec edges))] {:requested n :committed n}))
   :transactor-present-fn (constantly true)
   :reconcile-fn          (constantly 0)
   :collect-parallelism   par})

(defn- files-of [root] (mapv #(str root "/src/fx/" % ".clj") ["a" "b" "c"]))

(deftest scan-files-reports-a-phase-breakdown-and-parses-in-parallel
  (let [{:keys [status value error]}
        (sandbox/run!
         {:tree fixture-tree}
         (fn [{:keys [root]}]
           (let [files (files-of root)
                 lsp   (fn [p] (scan/kondo-first-analysis
                                {:kondo-fn kondo-data/resolve-for-files
                                 :lsp-fn (fn [_] (throw (ex-info "sidecar must not be asked" {})))
                                 :timeout-ms 100}
                                p))
                 seq-r (scan/scan-files! {:scope root :files files :ports (ports-for root lsp 1)})
                 par-r (scan/scan-files! {:scope root :files files :ports (ports-for root lsp 3)})]
             {:seq seq-r :par par-r})))
        {:keys [seq par]} value]
    (is (= :ok status) (pr-str error))
    (testing "every phase key is reported, in ms"
      (doseq [k [:analysis-ms :kondo-ms :lsp-wait-ms :nodes-ms :parse-ms :embed-ms
                 :edges-ms :reconcile-ms :total-ms]]
        (is (nat-int? (get-in par [:timings k])) (str k " " (pr-str (:timings par))))))
    (testing "the parallel parse indexes exactly what the serial one does"
      (is (= (:file-qns seq) (:file-qns par)))
      (is (= (:certified-files seq) (:certified-files par)))
      (is (= 3 (count (:certified-files par))))
      (is (some #(contains? % "fx.a/a2") (vals (:file-qns par)))))))

(deftest a-deferred-dump-indexes-nodes-but-certifies-nothing
  (let [{:keys [status value error]}
        (sandbox/run!
         {:tree fixture-tree}
         (fn [{:keys [root]}]
           (let [files (files-of root)
                 lsp   (fn [_] {:var-defs [] :call-graph [] :lsp-deferred :timeout})]
             (scan/scan-files! {:scope root :files files :ports (ports-for root lsp 2)}))))]
    (is (= :ok status) (pr-str error))
    (is (= :timeout (:lsp-deferred value)))
    (is (= #{} (:certified-files value)) "the next sync must revisit these files")
    (is (some #(contains? % "fx.c/c1") (vals (:file-qns value)))
        "nodes still indexed through the off-disk outline path")))

;; ---------------------------------------------------------------------------
;; 4. auto answers async when the sync would outlive the call
;; ---------------------------------------------------------------------------

(deftest auto-backgrounds-a-sync-that-cannot-fit-the-call
  (is (= 6500 (auto/expected-sync-ms {:stale 1 :deleted 0} {} 1500)))
  (is (= 9500 (auto/expected-sync-ms {:stale 1 :deleted 1} {:paths ["p"]} 1500)))
  (is (false? (auto/background-sync? {:stale 2} {} 60000 1500)) "2 files fit inline")
  (is (true? (auto/background-sync? {:stale 200} {} 60000 1500)) "200 files do not")
  (is (true? (auto/background-sync? {:stale 1} {:background true} 60000 1500))
      "explicit background is honoured"))
