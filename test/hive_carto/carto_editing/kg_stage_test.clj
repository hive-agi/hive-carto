;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-carto.carto-editing.kg-stage-test
  "CWF-0: every sub-stage of a scan-files! pass is recorded once per pass,
   with an :ok or :error outcome, through the `kg-stage/*record!*` port.
   No with-redefs: the sink is a dynamic port, the scan seams are ports."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.kg-stage :as kg-stage]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.adapters :as scan-adapters]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]))

(defn- recording-sink []
  (let [rows (atom [])]
    [rows (fn [k nanos outcome] (swap! rows conj [k nanos outcome]))]))

(defn- by-stage [rows]
  (group-by (comp second first) rows))

;; ---------------------------------------------------------------------------
;; the accumulator itself
;; ---------------------------------------------------------------------------

(deftest timed-returns-the-value-and-records-once-on-flush
  (let [[rows sink] (recording-sink)]
    (binding [kg-stage/*record!* sink]
      (let [acc (kg-stage/pass)]
        (is (= 3 (kg-stage/timed* acc :embed (constantly 3))))
        (is (= 4 (kg-stage/timed* acc :embed (constantly 4))))
        (is (empty? @rows) "nothing recorded before the pass closes")
        (kg-stage/flush! acc)
        (kg-stage/flush! acc)))
    (is (= 1 (count @rows)) "two runs of one stage are one row")
    (is (= [[:carto/kg-stage :embed] :ok]
           ((juxt first #(nth % 2)) (first @rows))))))

(deftest a-thrown-stage-is-an-error-row-and-rethrows
  (let [[rows sink] (recording-sink)]
    (binding [kg-stage/*record!* sink]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"boom"
            (kg-stage/timed* nil :reconcile #(throw (ex-info "boom" {}))))))
    (is (= [[[:carto/kg-stage :reconcile] :error]]
           (mapv (juxt first #(nth % 2)) @rows)))))

(deftest a-throwing-sink-never-reaches-the-caller
  (binding [kg-stage/*record!* (fn [& _] (throw (Exception. "sink down")))]
    (is (= :v (kg-stage/timed* nil :embed (constantly :v))))
    (let [acc (kg-stage/pass)]
      (kg-stage/timed* acc :embed (constantly 1))
      (is (nil? (kg-stage/flush! acc))))))

;; ---------------------------------------------------------------------------
;; a real scan-files! pass over a sandbox
;; ---------------------------------------------------------------------------

(def ^:private fixture-tree
  {"deps.edn" "{:paths [\"src\"]}\n"
   "src/kgs/a.clj" "(ns kgs.a)\n(defn a1 [x] (inc x))\n(defn a2 [x] (a1 x))\n"
   "src/kgs/b.clj" "(ns kgs.b (:require [kgs.a :as a]))\n(defn b1 [] (a/a2 1))\n"})

(defn- ports-for [root overrides]
  (merge
   {:scope-resolver-fn     (fn [_] {:project-id "kg-stage" :project-dir root})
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
    :embed-fn              (fn [entries pid]
                             (into {} (map (fn [[qn _]] [qn (digest/generate-entry-id qn pid)])) entries))
    :edge-writer-fn        (fn [edges _] (let [n (count (vec edges))] {:requested n :committed n}))
    :transactor-present-fn (constantly true)
    :reconcile-fn          (constantly 0)
    :collect-parallelism   1}
   overrides))

(def ^:private scan-stages
  #{:scan-files :source-sync :analysis :discovery :collectors
    :dependency-entries :register-grammars :snippet-resolve :embed
    :edge-write :reconcile :snippet-reconcile})

(defn- scan-rows [overrides]
  (let [[rows sink] (recording-sink)
        {:keys [status value error]}
        (sandbox/run!
         {:tree fixture-tree}
         (fn [{:keys [root]}]
           (binding [kg-stage/*record!* sink]
             (try
               (scan/scan-files! {:scope root
                                  :files (mapv #(str root "/src/kgs/" % ".clj") ["a" "b"])
                                  :ports (ports-for root overrides)})
               (catch Throwable t {:thrown (ex-message t)})))))]
    {:status status :value value :error error :rows @rows}))

(deftest every-scan-sub-stage-is-recorded-once-per-pass
  (let [{:keys [status error rows value]} (scan-rows {})
        grouped (by-stage rows)]
    (is (= :ok status) (pr-str error))
    (is (pos? (:edges value 0)) (pr-str (dissoc value :file-qns)))
    (is (= scan-stages (set (keys grouped))) (pr-str (keys grouped)))
    (doseq [s scan-stages]
      (is (= 1 (count (get grouped s))) (str s " recorded once"))
      (is (= :ok (nth (first (get grouped s)) 2)) (str s " ok")))
    (is (every? #(nat-int? (second %)) rows) "nanos are non-negative")
    (is (every? kg-stage/stages (keys grouped)) "only stages of the closed set")))

(deftest a-failed-stage-is-recorded-once-as-an-error
  (testing "an edge writer that throws marks :edge-write and the pass :error"
    (let [{:keys [rows]} (scan-rows {:edge-writer-fn (fn [_ _] (throw (ex-info "writer down" {})))})
          grouped (by-stage rows)]
      (is (contains? grouped :edge-write))
      (doseq [s (keys grouped)]
        (is (= 1 (count (get grouped s))) (str s " recorded once")))
      (is (= :error (nth (first (get grouped :edge-write)) 2)))))
  (testing "analysis that throws records :analysis and :scan-files as :error"
    (let [{:keys [rows]} (scan-rows {:lsp-data-fn (fn [_] (throw (ex-info "kondo down" {})))})
          grouped (by-stage rows)]
      (is (= :error (nth (first (get grouped :analysis)) 2)))
      (is (= :error (nth (first (get grouped :scan-files)) 2)))
      (is (= 1 (count (get grouped :scan-files))))
      (is (not (contains? grouped :discovery)) "no later stage ran"))))
