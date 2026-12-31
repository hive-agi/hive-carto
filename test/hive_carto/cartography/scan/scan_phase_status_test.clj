;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.scan-phase-status-test
  "CARTO-SCAN-PHASE-STUCK-QUEUED. No
   with-redefs: every seam is a port, an injected dep or a scan port map.

   1. While the embedder works, status reads :embedding with batch/chunk
      counters, not :queued / :collect.
   2. files-total is published once enumeration is done, before embedding.
   3. A running scan does not advertise the queue-claim timeout it is no
      longer governed by; it reports worker silence under its own name.
   4. Non-vacuity: a scan blocked inside its embedder renders a status
      payload distinguishable from a scan that was never claimed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.handlers.status-view :as sv]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.adapters :as scan-adapters]
            [hive-carto.cartography.scan.dedupe :as dedupe]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.progress :as progress]
            [hive-carto.cartography.scan.progress-view :as pv]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]))

(def ^:private fixture-tree
  {"deps.edn" "{:paths [\"src\"]}\n"
   "src/fx/a.clj" "(ns fx.a)\n(defn a1 [x] (inc x))\n(defn a2 [x] (a1 x))\n"
   "src/fx/b.clj" "(ns fx.b (:require [fx.a :as a]))\n(defn b1 [] (a/a2 1))\n"})

(defn- ports-for [pid root embed-fn]
  {:scope-resolver-fn     (fn [_] {:project-id pid :project-dir root})
   :lsp-data-fn           (fn [p] (scan/kondo-first-analysis
                                   {:kondo-fn kondo-data/resolve-for-files
                                    :lsp-fn (fn [_] {:var-defs [] :call-graph []})
                                    :timeout-ms 100}
                                   p))
   :remap-fn              (fn [_ _ _] identity)
   :call-site-usages-fn   (constantly [])
   :outline-provider      (scan-adapters/->StructuralOutlineProvider scan-adapters/get-outline)
   :source-path-sync      (reify ports/ISourcePathSync (-sync-source-paths! [_ _ _] nil))
   :dependency-entries-fn (constantly [])
   :register-grammars-fn  (fn [_] nil)
   :snippet-resolver-fn   (fn [_ _] {})
   :embed-fn              embed-fn
   :edge-writer-fn        (fn [edges _] (let [n (count (vec edges))] {:requested n :committed n}))
   :transactor-present-fn (constantly true)
   :reconcile-fn          (constantly 0)
   :collect-parallelism   2})

(defn- render [pid state]
  (let [now  (System/currentTimeMillis)
        prog (when (= :running (:status state)) (scan/progress pid))]
    (sv/render pid state {:now-ms now :progress prog
                          :derived-progress
                          (when prog (pv/derive-progress-view {:progress prog :now-ms now}))})))

;; ---------------------------------------------------------------------------
;; 4 (+1, 2, 3): blocking embedder vs never-claimed queue
;; ---------------------------------------------------------------------------

(deftest a-blocked-embed-is-distinguishable-from-a-never-claimed-scan
  (let [pid     (str "scan-phase-" (random-uuid))
        never   (str "scan-phase-never-" (random-uuid))
        entered (promise)
        release (promise)
        embed   (fn [entries p]
                  (deliver entered (count entries))
                  @release
                  (into {} (map (fn [[qn _]] [qn (digest/generate-entry-id qn p)])) entries))
        {:keys [status value error]}
        (sandbox/run!
         {:tree fixture-tree}
         (fn [{:keys [root]}]
           (let [files   [(str root "/src/fx/a.clj") (str root "/src/fx/b.clj")]
                 ;; Both scans start life the same way: dispatched, queued 1/1.
                 _       (scan/mark-queued! pid 1 1)
                 _       (progress/mark-queued! never 1 1)
                 ;; The worker claims `pid` (run-scope!* stamps :starting).
                 _       (scan/mark-started! pid)
                 started (System/currentTimeMillis)
                 fut     (future (scan/scan-files! {:scope root :files files
                                                    :ports (ports-for pid root embed)}))
                 forms   (deref entered 20000 ::timeout)
                 blocked (scan/progress pid)
                 running {:status :running :scan-id "s1" :started-at started
                          :claimed-at started :worker-seen-at (System/currentTimeMillis)
                          :queued-at (- started 5) :queue-position 1 :queue-total 1
                          :queue-timeout-ms 300000}
                 queued  (assoc (sstate/new-queue-state "s2" started 300000)
                                :queue-position 1 :queue-total 1)
                 views   {:blocked (render pid running) :never (render never queued)}
                 _       (deliver release :go)
                 result  (deref fut 20000 ::timeout)
                 after   (scan/progress pid)]
             {:forms forms :blocked blocked :views views :result result :after after})))
        {:keys [forms blocked views result after]} value
        b (:blocked views)
        n (:never views)]
    (is (= :ok status) (pr-str error))
    (is (pos-int? forms) "the embedder was actually entered (the scan really blocked)")
    (testing "1. a distinct :embedding phase with a batch counter"
      (is (= :embedding (:phase blocked)))
      (is (= 1 (:embed-batch blocked)))
      (is (pos-int? (:embed-batches blocked)))
      (is (= :embedding (:phase b)))
      (is (= 1 (get-in b [:embedding :embed-batch])))
      (is (re-find #"^embedding: batch 1/" (str (:message b))) (:message b)))
    (testing "2. files-total populated before embedding"
      (is (= 2 (:files-total blocked)))
      (is (= 2 (:files-total b))))
    (testing "3. no queue fields / claim deadline on a running scan"
      (is (not (contains? b :queue-timeout-ms)))
      (is (not (contains? b :queue-position)))
      (is (not (contains? b :queue-deadline-at)))
      (is (= 300000 (:worker-silence-timeout-ms b)))
      (is (false? (:worker-stalled? b))))
    (testing "4. the never-claimed scan reads as queued, the blocked one does not"
      (is (= "queued" (:status n)))
      (is (= "running" (:status b)))
      (is (= :queued (:phase (scan/progress never))))
      (is (number? (:queue-deadline-at n)) "the queued scan IS governed by the claim timeout")
      (is (not= (select-keys b [:status :phase :files-total :message])
                (select-keys n [:status :phase :files-total :message]))))
    (testing "the embed returning restores the phase"
      (is (map? result))
      (is (not= :embedding (:phase after))))))

(deftest a-claimed-scope-never-keeps-its-queued-slot
  (let [pid (str "scan-phase-claim-" (random-uuid))]
    (scan/mark-queued! pid 1 1)
    (scan-run/run-scope!* {:scan-running?   (constantly true)
                           :seed-running!   (fn [_] nil)
                           :finalize-scope! (fn [_ m] m)
                           :delta-gate      (fn [_ _] {:skip? true :stored-count 0})}
                          pid nil)
    (is (= :starting (:phase (scan/progress pid))))
    (is (= "starting: claimed by a worker, preparing the scan"
           (pv/phase-message :starting {})))))

;; ---------------------------------------------------------------------------
;; chunk counter through the dedupe core
;; ---------------------------------------------------------------------------

(deftest the-dedupe-core-reports-planned-and-indexed-chunks
  (let [events  (atom [])
        n       45
        entries (into {} (map (fn [i] [(str "ns/f" i) {:content (str "c" i) :type "snippet"}]))
                      (range n))
        r (dedupe/batch-add-memory-entries-core*
           {:find-existing-fn (constantly nil)
            :index-fn         (fn [chunk] (mapv :id chunk))
            :hash-fn          nil
            :gen-id-fn        digest/generate-entry-id
            :scope-fn         (fn [tags _] tags)
            :emit-fn          nil
            :progress         {:on-plan  #(swap! events conj [:plan %])
                               :on-chunk #(swap! events conj [:chunk %])}}
           entries "p")
        plans  (keep (fn [[k v]] (when (= k :plan) v)) @events)
        chunks (keep (fn [[k v]] (when (= k :chunk) v)) @events)]
    (is (= n (count r)))
    (is (= 1 (count plans)) "planned once, before the first chunk")
    (is (= (first plans) (count chunks)))
    (is (= n (reduce + chunks)))
    (is (= :plan (ffirst @events)))))

(deftest chunks-run-one-at-a-time
  (let [live (atom 0) peak (atom 0)
        misses (mapv (fn [i] {:id i}) (range 100))]
    (dedupe/index-misses! misses
                          (fn [chunk]
                            (swap! peak max (swap! live inc))
                            (Thread/sleep 2)
                            (swap! live dec)
                            (mapv :id chunk))
                          2 nil)
    (is (= 1 @peak) "one chunk in flight per scan: bounded load on the embedder")))

(deftest embedding-phase-fn-restores-the-phase-when-the-embed-throws
  (let [log (atom [])
        f   (scan/embedding-phase-fn (fn [_] (throw (ex-info "boom" {})))
                                     (fn [k forms] (swap! log conj [:begin k forms]))
                                     (fn [] (swap! log conj [:end])))]
    (is (thrown? clojure.lang.ExceptionInfo (f {:a 1 :b 2})))
    (is (= [[:begin 1 2] [:end]] @log))))
