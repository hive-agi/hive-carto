;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.reap-test
  "Trifecta for the polyglot DELETE seam — the GATE invariant.

   Two failures, opposite in direction, and a test suite that sees only one of
   them is worse than none:

     no reap    a rescan ADDS rows beside the old ones. The orphans are not
                inert: they carry well-formed `file:` and `line:` tags, so
                every reader treats a name nothing mints any more as live.

     reap first `pipeline/->scan` hands its `:on-failure` value to
                `index-scan!` UNCONDITIONALLY, and four provider error paths
                reach it with the engine installed. Sweeping on that value
                deletes the scope and re-adds nothing — and the caller cannot
                tell, because `execute! :index` stamps `:indexed? true` from
                the ACTION rather than from the report.

   So the count test and the degraded-value test are a PAIR. The count test is
   green while a scope wipe is live, which is exactly why it is not allowed to
   be the only one here.

   The store below is a map, but the SWEEP is the real
   `reconcile.entries/retract-stale-by-ns!` driven through its injected
   bridges, and the rows carry the real tags `promote/form->entry` mints. A
   mock sweep would pass while the `ns:`/`file:` coupling between the write
   path and the read path was broken, and that coupling is the whole hazard."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.reconcile.entries :as reconcile-entries]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]
            [hive-carto.cartography.scan.polyglot.promote :as promote]))

(defn- outlines
  "One Python file's outline. `qn-of` names each form, so a caller can rescan
   the SAME file under a different qualified-name scheme — the migration the
   reap exists to make survivable."
  [qn-of]
  [{:file   "src/m.py"
    :module "src.m"
    :lang   :py
    :forms  [{:name "main" :qn (qn-of "main") :kind :function
              :file "src/m.py" :abs-file "/repo/src/m.py" :line 10 :private? false}
             {:name "greet" :qn (qn-of "greet") :kind :function
              :file "src/m.py" :abs-file "/repo/src/m.py" :line 3 :private? false}]}])

(defn- scan-of
  "A complete PolyglotScan over `os`, with the entries the real promoter mints."
  [os]
  {:provider  :stub
   :outlines  os
   :entries   (promote/outlines->entries os)
   :edges     []
   :languages #{:py}
   :warnings  []})

(defn- store
  "A snippet store as a map of id -> row, plus the deps that drive it.

   `:embed-fn` upserts by carto address the way the batch index does.
   `:reap-fn` is the REAL sweep, handed bridges over this map: `:query-by-tags`
   answers rows carrying every requested tag, `:delete!` removes one by id."
  []
  (let [rows (atom {})
        log  (atom [])
        bridges {:query-by-tags (fn [tags _pid]
                                  (filterv #(every? (set (:tags %)) tags) (vals @rows)))
                 :delete!       (fn [id] (swap! log conj [:delete id])
                                  (swap! rows dissoc id))}]
    {:rows rows
     :log  log
     :deps {:embed-fn       (fn [entries]
                              (swap! log conj [:embed (set (keys entries))])
                              (reduce (fn [acc [qn entry]]
                                        (let [id (str "id:" qn)]
                                          (swap! rows assoc id (assoc entry :id id))
                                          (assoc acc qn id)))
                                      {}
                                      entries))
            :write-edges-fn (fn [edges] {:committed (count edges) :requested (count edges)})
            :reap-fn        (fn [ns->keep]
                              (swap! log conj [:reap ns->keep])
                              (reconcile-entries/retract-stale-by-ns! "p" ns->keep bridges))}}))

(defn- qns [rows]
  (set (keep (fn [row] (some #(when (.startsWith ^String % "qn:") (subs % 3)) (:tags row)))
             (vals rows))))

(deftest a-rescan-replaces-rather-than-accumulating
  (let [{:keys [rows deps]} (store)
        plain  (fn [n] (str "src.m/" n))
        recv   (fn [n] (str "src.m/" n "::(*Handler)"))]

    (testing "the first scan indexes both forms"
      (index/index-scan! deps (scan-of (outlines plain)))
      (is (= #{"src.m/main" "src.m/greet"} (qns @rows))))

    (testing "an identical rescan is a fixpoint — no doubling, nothing retracted"
      (let [report (index/index-scan! deps (scan-of (outlines plain)))]
        (is (= 2 (count @rows)))
        (is (= 0 (:retracted (:reap-summary report)))
            "every row was re-minted under the same address, so none is stale")))

    (testing "a rescan under a NEW name scheme leaves ONLY the new addresses"
      (let [report (index/index-scan! deps (scan-of (outlines recv)))]
        (is (= #{"src.m/main::(*Handler)" "src.m/greet::(*Handler)"} (qns @rows))
            "without the reap these four would coexist, and the two orphans would
             still carry live-looking file: and line: tags")
        (is (= 2 (count @rows)))
        (is (= 2 (:retracted (:reap-summary report))))))))

(deftest a-degraded-scan-sweeps-NOTHING
  ;; The test that matters. The one above is green while a scope wipe is live.
  (let [degraded (pipeline/->scan (r/err :polyglot/index-failed {:error :cbm/nonzero-exit}))]

    (testing "the value under test is the one the pipeline actually produces"
      (is (nil? (:provider degraded)))
      (is (= {} (:entries degraded)))
      (is (= [] (:edges degraded)))
      (is (= [] (:outlines degraded))))

    (let [{:keys [rows log deps]} (store)]
      (index/index-scan! deps (scan-of (outlines #(str "src.m/" %))))
      (reset! log [])
      (let [report (index/index-scan! deps degraded)]
        (testing "ZERO delete calls — the seam is never even reached"
          (is (= [] @log)))
        (testing "and the scope the previous scan indexed is still there"
          (is (= 2 (count @rows))))
        (testing "the refusal is REPORTED, not spelled like an empty sweep"
          (is (= {:retracted 0 :reason :scan-degraded} (:reap-summary report)))
          (is (nil? (:provider report))))))))

(deftest an-empty-entry-set-is-not-a-deletion
  ;; The complement: the provider survived but returned nothing. Same refusal,
  ;; because a scan that saw no forms is evidence about the SCAN, not about the
  ;; scope — `:polyglot/nodes-empty` names the engine-version-bump case.
  (let [{:keys [rows log deps]} (store)]
    (index/index-scan! deps (scan-of (outlines #(str "src.m/" %))))
    (reset! log [])
    (let [report (index/index-scan! deps {:provider :stub :outlines [] :entries {}
                                          :edges [] :languages #{} :warnings []})]
      (is (= [] @log))
      (is (= 2 (count @rows)))
      (is (= {:retracted 0 :reason :scan-degraded} (:reap-summary report))))))

(deftest the-reap-runs-after-the-embed
  ;; Order, not timing. Reaping first empties the scope for the width of the
  ;; embed, and a crash in between empties it for good.
  (let [{:keys [log deps]} (store)]
    (index/index-scan! deps (scan-of (outlines #(str "src.m/" %))))
    (is (= [:embed :reap] (mapv first @log)))))

(deftest the-sweep-is-scoped-to-the-files-this-scan-outlined
  ;; A provider that returned half a scope must not have the other half's
  ;; absence read as a deletion.
  (let [{:keys [rows deps]} (store)
        two-files (conj (outlines #(str "src.m/" %))
                        {:file "src/other.py" :module "src.m" :lang :py
                         :forms [{:name "aux" :qn "src.m/aux" :kind :function
                                  :file "src/other.py" :abs-file "/repo/src/other.py"
                                  :line 1 :private? false}]})]
    (index/index-scan! deps (scan-of two-files))
    (is (= #{"src.m/main" "src.m/greet" "src.m/aux"} (qns @rows)))

    (testing "rescanning ONE file of the module leaves the sibling file's row alone"
      (let [report (index/index-scan! deps (scan-of (outlines #(str "src.m/" % "2"))))]
        (is (= #{"src.m/main2" "src.m/greet2" "src.m/aux"} (qns @rows))
            "src/other.py was not in this scan's outlines, so its row is not this
             scan's to retract — same module, different file")
        (is (= 2 (:retracted (:reap-summary report))))))))

(deftest the-keep-spec-is-minted-from-the-same-projection-as-the-stored-tags
  ;; The coupling the card names: `form->entry` mints the `file:` tag and
  ;; `outlines->reap-spec` selects rows BY it. Two spellings and the sweep
  ;; addresses rows that do not exist while missing the ones that do.
  (let [os      (outlines #(str "src.m/" %))
        entries (promote/outlines->entries os)
        spec    (promote/outlines->reap-spec os)
        tagged  (fn [prefix] (set (mapcat (fn [e] (keep #(when (.startsWith ^String % prefix)
                                                           (subs % (count prefix)))
                                                        (:tags e)))
                                          (vals entries))))]
    (is (= (tagged "ns:") (set (keys spec))))
    (is (= (tagged "file:") (get-in spec ["src.m" :files])))
    (is (= (tagged "qn:") (get-in spec ["src.m" :qns])))
    (testing "the file tag is the ABSOLUTE path, which is what a reader opens"
      (is (= #{"/repo/src/m.py"} (get-in spec ["src.m" :files]))))))

(deftest without-a-reap-seam-the-pass-is-append-only
  ;; Every caller written before the seam existed passes no `:reap-fn`, and
  ;; must keep the behaviour it had. Silence is not the same as a clean sweep,
  ;; so the report says which one this was.
  (let [{:keys [rows deps]} (store)
        no-reap (dissoc deps :reap-fn)]
    (index/index-scan! no-reap (scan-of (outlines #(str "src.m/" %))))
    (let [report (index/index-scan! no-reap (scan-of (outlines #(str "src.m/" % "b"))))]
      (is (= 4 (count @rows)) "append-only, exactly as before the seam")
      (is (= {:retracted 0 :reason :no-reap-seam} (:reap-summary report))))))

(deftest a-reap-that-throws-does-not-fail-the-scan-it-only-tidies
  (let [{:keys [rows deps]} (store)
        boom (assoc deps :reap-fn (fn [_] (throw (ex-info "store down" {}))))
        report (index/index-scan! boom (scan-of (outlines #(str "src.m/" %))))]
    (is (= 2 (:entries report)) "the entries were written and stay written")
    (is (= 2 (count @rows)))
    (is (= {:retracted 0 :reason :reap-failed} (:reap-summary report)))))

(deftest the-reap-phase-is-timed-and-has-a-progress-name
  (let [{:keys [deps]} (store)
        seen   (atom [])
        report (index/index-scan! (assoc deps :progress-fn #(swap! seen conj %))
                                  (scan-of (outlines #(str "src.m/" %))))]
    (is (contains? (:timings report) :reap-ms))
    (is (= [:embed-ms :reap-ms :outline-hash-ms] @seen)
        "no :edge-write-ms — this scan carries no edges")
    (is (= :reap (index/timing-key->phase :reap-ms))
        "an unmapped timing key reports NO phase, so the trace would go dark here"))

  (testing "a refused reap times nothing — a phase that did not run has no number"
    (let [{:keys [deps]} (store)
          report (index/index-scan! deps {:provider :stub :outlines [] :entries {}
                                          :edges [] :languages #{} :warnings []})]
      (is (not (contains? (:timings report) :reap-ms))))))
