;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.index-test
  "Trifecta for the polyglot store boundary — the ORDER invariant.

   An EdgeMap addresses carto ENTRY IDS, and those ids exist only after the
   embed returns them. So the boundary must embed FIRST and build edges from
   the returned id map SECOND. Building edges from anything else — the scan's
   own addresses, a pre-seeded map, an id map captured before the embed — is
   the defect this namespace exists to catch: it writes edges pointing at ids
   the store does not have.

   Every test injects `:embed-fn`/`:write-edges-fn`; nothing here touches a
   store, a vector db, or the engine binary.

   Hand-written below what a schema cannot state:
     - embed-before-edges, asserted by ORDER of the recorded calls
     - an endpoint the embed did not return is DROPPED and COUNTED, never
       written with a dangling id
     - an embed that yields nothing writes NO edges at all (not an empty
       write — no write call)
     - a degraded scan (provider failure) still produces a zero report with
       the reason, and still never calls the edge writer"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]))

(defn- recording-deps
  "deps + the call log they append to. `ids` is what the embed returns."
  [ids]
  (let [log (atom [])]
    [{:embed-fn       (fn [entries]
                        (swap! log conj [:embed (set (keys entries))])
                        (select-keys ids (keys entries)))
      :write-edges-fn (fn [edges]
                        (swap! log conj [:write (vec edges)])
                        {:committed (count edges) :requested (count edges)})}
     log]))

(def scan
  {:provider  :stub
   :outlines  [{:file "src/m.py" :module "src.m" :lang :py
                :forms [{:name "main" :qn "src.m/main" :kind :function
                         :file "src/m.py" :line 10 :private? false}
                        {:name "greet" :qn "src.m/greet" :kind :function
                         :file "src/m.py" :line 3 :private? false}]}]
   :entries   {"src.m/main"  {:type "snippet" :content "(function src.m/main)"
                              :tags ["carto"] :duration "long"}
               "src.m/greet" {:type "snippet" :content "(function src.m/greet)"
                              :tags ["carto"] :duration "long"}}
   :edges     [{:from "src.m/main" :to "src.m/greet" :rel :calls
                :line 11 :confidence 0.95}]
   :languages #{:py}
   :warnings  []})

(deftest embed-runs-before-edges-are-built
  (let [[deps log] (recording-deps {"src.m/main" "id-1" "src.m/greet" "id-2"})
        report     (index/index-scan! deps scan)]
    (testing "the embed is the first effect, the edge write the second"
      (is (= [:embed :write] (mapv first @log))))
    (testing "edges address the ids the embed returned, not the scan's addresses"
      (is (= [{:from "id-1" :to "id-2" :relation :depends-on
               :source-type :stub-static :confidence 0.95 :line 11}]
             (second (second @log)))))
    (testing "the report names exactly these fields — a new key cannot appear unnoticed"
      (is (= #{:provider :status :reason :files :forms :entries :edges-collected
               :edges-committed :edges-requested :edges-dropped :files-hashed
               :files-barren :hash-summary :reap-summary :timings :languages :warnings}
             (set (keys report)))))
    (is (= {:provider :stub :status :ok :reason nil :files 1 :forms 2 :entries 2
            :edges-collected 1 :edges-committed 1 :edges-requested 1
            :edges-dropped 0 :files-hashed 0 :files-barren 0 :hash-summary {}
            :reap-summary {:retracted 0 :reason :no-reap-seam}
            :languages #{:py} :warnings []}
           (dissoc report :timings)))
    (testing "every phase the report ran is timed, and ONLY those"
      ;; No :hash-ms and no :barren-hash-ms: these deps carry neither a hash-fn
      ;; nor a walk-fn, so those phases never ran. A key for a phase that did
      ;; not run would be a fabricated measurement.
      (is (= #{:embed-ms :edge-write-ms :outline-hash-ms}
             (set (keys (:timings report)))))
      (is (every? number? (vals (:timings report)))))))

(deftest progress-is-reported-on-ENTRY-in-the-order-phases-run
  ;; A scan that outlives its caller must say where it IS. A phase announced on
  ;; completion says nothing about the scan stuck inside one, so the reporter
  ;; fires BEFORE the work — pinned by reporting from inside the phase itself.
  (let [seen     (atom [])
        [deps _] (recording-deps {"src.m/main" "id-1" "src.m/greet" "id-2"})
        report   (index/index-scan!
                  (assoc deps
                         :progress-fn     (fn [phase] (swap! seen conj phase))
                         :hash-fn         (fn [h] {:added (count h)})
                         :content-hash-fn (fn [path] (str "sha-" path))
                         :walk-fn         (fn [_] ["src/m.py" "src/other.py"]))
                  scan)]
    (testing "every timed phase announced itself, and nothing else did"
      (is (= (set @seen) (set (keys (:timings report))))
          "a phase timed under one name and reported under another is a drift"))
    (testing "the order is the order the work runs in"
      (is (= [:embed-ms :edge-write-ms :outline-hash-ms :barren-hash-ms :hash-ms]
             @seen)))
    (testing "a reporter that throws does not fail the scan it only describes"
      (is (= 2 (:entries (index/index-scan!
                          (assoc deps :progress-fn
                                 (fn [_] (throw (ex-info "reporter down" {}))))
                          scan)))))))

(deftest the-two-phase-vocabularies-cannot-drift
  ;; :timings names where the COST went; scan-progress phases name where the
  ;; scan IS. They are separate vocabularies joined by ONE map, so the gate is
  ;; that every timing key the scan can emit has a phase to report under.
  (let [[deps _] (recording-deps {"src.m/main" "id-1" "src.m/greet" "id-2"})
        emitted  (atom #{})
        report   (index/index-scan!
                  (assoc deps
                         :progress-fn     (fn [k] (swap! emitted conj k))
                         :hash-fn         (fn [h] {:added (count h)})
                         :content-hash-fn (fn [p] (str "sha-" p))
                         :walk-fn         (fn [_] ["src/m.py" "src/other.py"]))
                  scan)]
    (testing "every timing key the store side emits is mapped to a phase"
      (is (every? index/timing-key->phase (keys (:timings report)))
          "an unmapped key reports NO phase, so the trace would go dark there"))
    (testing "and the reporter saw exactly the keys that were timed"
      (is (= @emitted (set (keys (:timings report)))))))

  (testing "the engine reads are mapped too — they are the slow half"
    ;; These are emitted by the decorator inside analyze-project!, not by
    ;; index-scan!, so they cannot appear in the loop above.
    (is (every? index/timing-key->phase [:index-ms :nodes-ms :edges-ms])))

  (testing "an unmapped key is reported as nothing, never as a made-up phase"
    (let [f (index/phase-reporter "p")]
      (is (nil? (f :total-ms))
          ":total-ms is a summary, not a phase the scan is ever IN"))))

(deftest a-walked-file-the-engine-skipped-is-still-tracked
  (testing "the barren set is what stops a scanned scope reading as :added forever"
    (let [[deps _] (recording-deps {"src.m/main" "id-1" "src.m/greet" "id-2"})
          persisted (atom nil)
          walked    ["src/m.py" "src/untouched.py" "scripts/run.sh"]
          report    (index/index-scan!
                     (assoc deps
                            :hash-fn         (fn [h] (reset! persisted h) {:added (count h)})
                            :content-hash-fn (fn [path] (str "sha-" path))
                            :walk-fn         (fn [_tracked] walked))
                     scan)]
      (testing "every walked file is hashed, outlined or not"
        (is (= {"src/m.py"          "sha-src/m.py"
                "src/untouched.py"  "sha-src/untouched.py"
                "scripts/run.sh"    "sha-scripts/run.sh"}
               @persisted)))
      (testing "the report separates what the engine handled from what it skipped"
        (is (= 3 (:files-hashed report)))
        (is (= 2 (:files-barren report))))
      (testing "and the walk-and-hash pass is timed apart from the provider reads"
        ;; The complement of the key-set gate above: those phases were ABSENT
        ;; when they did not run, and must be PRESENT now that they do — the
        ;; filesystem walk is the cost this card exists to make visible.
        (is (= #{:embed-ms :edge-write-ms :outline-hash-ms :barren-hash-ms :hash-ms}
               (set (keys (:timings report))))))))

  (testing "without a walk seam the baseline is the outlined set alone"
    (let [[deps _] (recording-deps {"src.m/main" "id-1" "src.m/greet" "id-2"})
          persisted (atom nil)
          report    (index/index-scan!
                     (assoc deps
                            :hash-fn         (fn [h] (reset! persisted h) {:added (count h)})
                            :content-hash-fn (fn [path] (str "sha-" path)))
                     scan)]
      (is (= {"src/m.py" "sha-src/m.py"} @persisted))
      (is (= 1 (:files-hashed report)))
      (is (= 0 (:files-barren report)))))

  (testing "a scan that outlined nothing does not walk — an empty tier is not a barren one"
    (let [[deps _] (recording-deps {})
          walked?  (atom false)
          report   (index/index-scan!
                    (assoc deps
                           :hash-fn         (fn [h] {:added (count h)})
                           :content-hash-fn (fn [path] (str "sha-" path))
                           :walk-fn         (fn [_] (reset! walked? true) ["a.py"]))
                    (assoc scan :outlines [] :entries {} :edges []))]
      (is (false? @walked?))
      (is (= 0 (:files-barren report))))))

(deftest an-unindexed-endpoint-is-dropped-and-counted
  (let [[deps log] (recording-deps {"src.m/main" "id-1"})
        report     (index/index-scan! deps scan)]
    (testing "no edge is written with a dangling id"
      (is (= [:embed] (mapv first @log))))
    (is (= 1 (:entries report)))
    (is (= 0 (:edges-collected report)))
    (is (= 1 (:edges-dropped report)))
    (is (= 0 (:edges-committed report)))))

(deftest an-empty-embed-writes-nothing
  (let [[deps log] (recording-deps {})
        report     (index/index-scan! deps (assoc scan :entries {}))]
    (is (= [] @log) "neither seam is called when there is nothing to index")
    (is (= 0 (:entries report)))
    (is (= 0 (:edges-collected report)))
    (is (= 1 (:edges-dropped report)))))

(deftest a-degraded-scan-reports-and-writes-nothing
  (let [[deps log] (recording-deps {"src.m/main" "id-1"})
        degraded   (pipeline/->scan (r/err :polyglot/index-failed
                                                         {:error :cbm/nonzero-exit}))
        report     (index/index-scan! deps degraded)]
    (is (= [] @log))
    (is (= 0 (:entries report)))
    (is (= 0 (:files report)))
    (is (= 1 (count (:warnings report))))
    (is (nil? (:provider report)))))

(deftest partial-commit-is-reported-not-masked
  (let [log  (atom [])
        deps {:embed-fn       (fn [entries] (swap! log conj :embed)
                                (zipmap (keys entries) ["id-1" "id-2"]))
              :write-edges-fn (fn [edges] (swap! log conj :write)
                                {:committed 0 :requested (count edges)})}
        report (index/index-scan! deps scan)]
    (testing "committed and requested are different units and both survive"
      (is (= 1 (:edges-collected report)))
      (is (= 0 (:edges-committed report)))
      (is (= 1 (:edges-requested report))))))
