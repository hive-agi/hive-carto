;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.delta-gate-test
  "Contract for the pre-scan delta gate — the admission check that lets
   `carto scan` skip a scope whose files are all unchanged.

   Three collaborating pieces are covered here:
     1. `scan.delta/decide`  — the pure verdict (truth table + the invariant
        that :skip? true is reachable ONLY via :up-to-date).
     2. `scan.hashes/store-hashes!*` — the carry-forward split that makes the
        gate reachable at all: a stored row whose file is still on disk must
        survive a scan that did not index it, otherwise `query-stale` reports
        it :added forever and the strategy is never :warm-fresh.
     3. `handlers.scan-run/run-scope!*` — that a :skip? verdict really does
        bypass scan-project!, and that force / an absent gate do not.

   No backend: the hash store is an in-memory stub, the gate and lifecycle
   collaborators are injected."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.scan.delta :as delta]
            [hive-carto.cartography.scan.hashes :as hashes]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.handlers.scan-run :as scan-run]
            [hive-carto.cartography.baseline :as baseline]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.scan :as scan]))

;; =============================================================================
;; 1. delta/decide — pure verdict
;; =============================================================================

(deftest decide-skips-only-when-warm-fresh
  (testing "an unchanged warm scope is the ONLY skip"
    (is (= {:skip? true :reason :up-to-date}
           (delta/decide {:strategy :warm-fresh :stored-count 42})))))

(deftest decide-scans-on-every-other-input
  (testing "force wins over an otherwise-skippable scope"
    (is (= {:skip? false :reason :forced}
           (delta/decide {:strategy :warm-fresh :force? true}))))
  (testing "widened source coverage wins over a clean baseline — the hash set
            never tracked the newly covered roots, so it cannot see them"
    (is (= {:skip? false :reason :coverage-changed}
           (delta/decide {:strategy :warm-fresh :coverage-changed? true}))))
  (testing "a cold scope scans"
    (is (= {:skip? false :reason :cold}
           (delta/decide {:strategy :cold}))))
  (testing "a stale scope scans"
    (is (= {:skip? false :reason :warm-stale}
           (delta/decide {:strategy :warm-stale}))))
  (testing "a failed probe scans — uncertainty must never skip"
    (is (= {:skip? false :reason :detection-failed}
           (delta/decide {:strategy nil})))
    (is (= {:skip? false :reason :detection-failed}
           (delta/decide {})))))

(deftest decide-precedence-is-force-then-coverage
  (testing "force outranks coverage-changed"
    (is (= :forced (:reason (delta/decide {:force? true :coverage-changed? true
                                           :strategy :warm-fresh})))))
  (testing "coverage-changed outranks a nil strategy"
    (is (= :coverage-changed
           (:reason (delta/decide {:coverage-changed? true :strategy nil}))))))

(deftest skip-true-implies-up-to-date
  (testing "no combination of inputs yields :skip? true with another reason"
    (let [bools [true false nil]
          strategies [:cold :warm :warm-stale :warm-fresh nil]
          verdicts (for [f bools c bools s strategies]
                     (delta/decide {:force? f :coverage-changed? c :strategy s}))]
      (is (every? (fn [{:keys [skip? reason]}]
                    (or (not skip?) (= :up-to-date reason)))
                  verdicts))
      (is (some :skip? verdicts) "the truth table does reach a skip"))))

(deftest skipped-result-is-shaped-like-a-scan-result
  (let [r (delta/skipped-result "hive-mcp" 1278)]
    (is (true? (:skipped r)))
    (is (= :up-to-date (:reason r)))
    (is (= 0 (:files r)) "counters are explicitly zeroed, not absent")
    (is (= 0 (:snippets r)))
    (is (= 0 (:edges r)))
    (is (= 1278 (:hashes r)) "tracked-file count is carried through")
    (is (= [] (:errors r)))
    (is (= [] (:warnings r)))
    (testing "a nil stored-count degrades to 0 rather than NPE-ing downstream"
      (is (= 0 (:hashes (delta/skipped-result "x" nil)))))))

;; =============================================================================
;; 2. store-hashes!* — carry-forward vs real removal
;; =============================================================================

(defn- stub-store
  "In-memory hash store. `on-disk` is the set of paths `exists?` answers true
   for. Returns [store deleted-ids-atom added-atom]."
  [rows on-disk]
  (let [deleted (atom [])
        added   (atom [])
        entries (mapv (fn [[fp sha]]
                        {:id (str "id:" fp)
                         :content sha
                         :tags [tags/carto-tag tags/perfile-hash-tag
                                (tags/file-path-tag fp) (tags/sha-tag sha)]})
                      rows)]
    [{:query   (fn [tags]
                 (if (some #{tags/perfile-hash-tag} tags) entries []))
      :add!    (fn [e] (swap! added conj e) (:id e))
      :delete! (fn [id] (swap! deleted conj id))
      :exists? (fn [fp] (contains? on-disk fp))}
     deleted
     added]))

(deftest absent-but-still-on-disk-is-preserved-not-deleted
  (testing "a stored row this scan did not index survives when the file exists —
            this is what stops query-stale reporting it :added forever"
    (let [[store deleted] (stub-store {"/repo/src/kept.clj"  "aaa"
                                       "/repo/src/gone.clj"  "bbb"}
                                      #{"/repo/src/kept.clj"})
          summary (hashes/store-hashes!* store {} "proj")]
      (is (= ["id:/repo/src/gone.clj"] @deleted)
          "only the file that is actually gone is reaped")
      (is (= 1 (:deleted summary)))
      (is (= 1 (:preserved summary))))))

(deftest a-probe-failure-preserves
  (testing "exists? throwing counts as still-there — losing a row costs a
            permanent phantom, keeping one costs a stale sha"
    (let [deleted (atom [])
          store   {:query   (fn [tags]
                              (if (some #{tags/perfile-hash-tag} tags)
                                [{:id "id:x" :content "aaa"
                                  :tags [tags/carto-tag tags/perfile-hash-tag
                                         (tags/file-path-tag "/repo/x.clj")
                                         (tags/sha-tag "aaa")]}]
                                []))
                   :add!    (fn [e] (:id e))
                   :delete! (fn [id] (swap! deleted conj id))
                   :exists? (fn [_] (throw (ex-info "probe blew up" {})))}
          summary (hashes/store-hashes!* store {} "proj")]
      (is (= [] @deleted))
      (is (= 0 (:deleted summary)))
      (is (= 1 (:preserved summary))))))

(deftest preservation-does-not-block-a-real-update
  (testing "a preserved row is untouched, while an indexed file still upserts"
    (let [[store deleted added]
          (stub-store {"/repo/untracked.clj" "aaa"
                       "/repo/tracked.clj"   "old"}
                      #{"/repo/untracked.clj" "/repo/tracked.clj"})
          summary (hashes/store-hashes!* store {"/repo/tracked.clj" "new"} "proj")]
      (is (= ["id:/repo/tracked.clj"] @deleted)
          "the delete here is the delete-then-insert upsert, not a removal")
      (is (= 1 (count @added)))
      (is (= 1 (:updated summary)))
      (is (= 1 (:preserved summary)))
      (is (= 0 (:deleted summary)) "no row was reaped"))))

(deftest deleted-paths-names-only-the-files-proven-gone
  (testing "the reaped paths ride out on the summary, so a caller can retract
            the vanished file's snippets + edges — the whole-ns deletion that
            keep-qns reconciliation structurally cannot see"
    (let [[store] (stub-store {"/repo/src/kept.clj" "aaa"
                               "/repo/src/gone.clj" "bbb"}
                              #{"/repo/src/kept.clj"})
          summary (hashes/store-hashes!* store {} "proj")]
      (is (= #{"/repo/src/gone.clj"} (set (:deleted-paths summary))))
      (is (= 1 (:deleted summary)))
      (is (= 1 (:preserved summary))
          "the still-on-disk file is carried forward, never named gone")))

  (testing "a file this pass merely did not index is NOT named gone"
    (let [[store] (stub-store {"/repo/src/kept.clj" "aaa"}
                              #{"/repo/src/kept.clj"})
          summary (hashes/store-hashes!* store {} "proj")]
      (is (empty? (:deleted-paths summary)))))

  (testing "a throwing probe names nothing gone — uncertainty never reaps"
    (let [store   {:query   (fn [tags]
                              (if (some #{tags/perfile-hash-tag} tags)
                                [{:id "id:x" :content "aaa"
                                  :tags [tags/carto-tag tags/perfile-hash-tag
                                         (tags/file-path-tag "/repo/x.clj")
                                         (tags/sha-tag "aaa")]}]
                                []))
                   :add!    (fn [e] (:id e))
                   :delete! (fn [_] nil)
                   :exists? (fn [_] (throw (ex-info "probe blew up" {})))}
          summary (hashes/store-hashes!* store {} "proj")]
      (is (empty? (:deleted-paths summary))))))

;; =============================================================================
;; 3. run-scope!* — the gate actually short-circuits the pipeline
;; =============================================================================

(defn- lifecycle-deps
  "Minimal run-scope!* deps; `scanned` records scan-project! invocations and
   `final` captures what finalize-scope! was handed."
  [gate scanned final]
  {:scan-running?   (constantly true)
   :seed-running!   (fn [_] nil)
   :finalize-scope! (fn [pid m] (reset! final [pid m]) m)
   :delta-gate      gate
   :scan-fn         (fn [pid] (swap! scanned conj pid) {:files 1 :errors []})})

(deftest gate-skip-bypasses-the-pipeline
  (testing ":skip? true finalizes with a skipped result and never calls scan"
    (let [scanned (atom []) final (atom nil)]
      (with-redefs [hive-carto.cartography.scan/scan-project!
                    (fn [{:keys [scope]}] (swap! scanned conj scope) {:files 99})]
        (scan-run/run-scope!*
         (dissoc (lifecycle-deps (fn [_ _] {:skip? true :reason :up-to-date
                                            :stored-count 7})
                                 scanned final)
                 :scan-fn)
         "hive-mcp" nil))
      (is (= [] @scanned) "scan-project! must not run")
      (let [[pid {:keys [result]}] @final]
        (is (= "hive-mcp" pid))
        (is (true? (:skipped result)))
        (is (= 7 (:hashes result)))))))

(deftest gate-scan-verdict-runs-the-pipeline
  (testing ":skip? false runs scan-project! as before"
    (let [scanned (atom []) final (atom nil)]
      (with-redefs [hive-carto.cartography.scan/scan-project!
                    (fn [{:keys [scope]}] (swap! scanned conj scope) {:files 99})]
        (scan-run/run-scope!*
         (dissoc (lifecycle-deps (fn [_ _] {:skip? false :reason :warm-stale})
                                 scanned final)
                 :scan-fn)
         "hive-mcp" nil))
      (is (= ["hive-mcp"] @scanned))
      (is (= 99 (:files (:result (second @final))))))))

(deftest absent-gate-always-scans
  (testing "a deps map with no :delta-gate keeps the pre-gate behaviour"
    (let [scanned (atom []) final (atom nil)]
      (with-redefs [hive-carto.cartography.scan/scan-project!
                    (fn [{:keys [scope]}] (swap! scanned conj scope) {:files 99})]
        (scan-run/run-scope!*
         (dissoc (lifecycle-deps nil scanned final) :scan-fn :delta-gate)
         "hive-mcp"))
      (is (= ["hive-mcp"] @scanned)))))

(deftest gate-receives-the-opts-it-needs-to-honour-force
  (testing "run-scope!* hands opts through so :force? reaches the gate"
    (let [seen (atom nil) scanned (atom []) final (atom nil)]
      (with-redefs [hive-carto.cartography.scan/scan-project!
                    (fn [_] {:files 99})]
        (scan-run/run-scope!*
         (dissoc (lifecycle-deps (fn [_ opts] (reset! seen opts)
                                   {:skip? false :reason :forced})
                                 scanned final)
                 :scan-fn)
         "hive-mcp" {:force? true}))
      (is (= {:force? true} @seen)))))

;; =============================================================================
;; 4. probe-delta — an incomplete staleness answer must not read as "clean"
;; =============================================================================

(deftest roots-unresolved-is-unknown-not-clean
  (testing "query-stale reports :changed-count 0 when it could not walk the
            source roots — byte-identical to a genuinely clean scope. The probe
            must refuse to trust it, or the gate skips a stale scope (this
            actually happened to hive-knowledge on 2026-07-31)."
    (with-redefs [hive-carto.cartography.config/resolve-scan-scope
                  (fn [_] {:project-id "p" :project-dir "/tmp/p"})
                  hive-carto.cartography.scan/sync-source-paths!
                  (fn [_ _] {:changed? false})
                  hive-carto.cartography.baseline/collect-state
                  (fn [_] {:total-tracked 485 :stale-files [] :changed-count 0
                           :added-detection :roots-unresolved :scope "p"})]
      (let [probe (scan-run/probe-delta "p" false)]
        (is (nil? (:strategy probe))
            "an unverifiable answer is no answer")
        (is (= 485 (:stored-count probe))
            "the tracked count still rides along for messaging")
        (is (= {:skip? false :reason :detection-failed} (delta/decide probe)))))))

(deftest ok-detection-is-trusted
  (testing "the same shape with :added-detection :ok does classify + skip"
    (with-redefs [hive-carto.cartography.config/resolve-scan-scope
                  (fn [_] {:project-id "p" :project-dir "/tmp/p"})
                  hive-carto.cartography.scan/sync-source-paths!
                  (fn [_ _] {:changed? false})
                  hive-carto.cartography.baseline/collect-state
                  (fn [_] {:total-tracked 485 :stale-files [] :changed-count 0
                           :added-detection :ok :scope "p"})]
      (let [probe (scan-run/probe-delta "p" false)]
        (is (= :warm-fresh (:strategy probe)))
        (is (= 485 (:stored-count probe)))
        (is (= {:skip? true :reason :up-to-date} (delta/decide probe)))))))

(deftest no-baseline-is-unknown-not-clean
  (testing "an empty hash baseline computes NEITHER :added nor :deleted, so its
            :changed-count 0 is unknown. Trust is an allowlist on :ok — a
            denylist naming only :roots-unresolved would trust this one."
    (with-redefs [hive-carto.cartography.config/resolve-scan-scope
                  (fn [_] {:project-id "p" :project-dir "/tmp/p"})
                  hive-carto.cartography.scan/sync-source-paths!
                  (fn [_ _] {:changed? false})
                  hive-carto.cartography.baseline/collect-state
                  (fn [_] {:total-tracked 0 :stale-files [] :changed-count 0
                           :added-detection :no-baseline :scope "p"})]
      (let [probe (scan-run/probe-delta "p" false)]
        (is (nil? (:strategy probe))
            "an unverifiable answer is no answer")
        (is (= 0 (:stored-count probe)))
        (is (false? (:skip? (delta/decide probe))))))))

(deftest a-throwing-collect-is-also-unknown
  (testing "collect-state blowing up lands on the same refuse-to-skip path"
    (with-redefs [hive-carto.cartography.config/resolve-scan-scope
                  (fn [_] {:project-id "p" :project-dir "/tmp/p"})
                  hive-carto.cartography.scan/sync-source-paths!
                  (fn [_ _] {:changed? false})
                  hive-carto.cartography.baseline/collect-state
                  (fn [_] (throw (ex-info "store down" {})))]
      (let [probe (scan-run/probe-delta "p" false)]
        (is (nil? (:strategy probe)))
        (is (= {:skip? false :reason :detection-failed} (delta/decide probe)))))))

(deftest coverage-change-outranks-a-clean-baseline
  (testing "a widened source-path set forces a scan even when the hash delta is
            empty — the stored hashes never tracked the new roots"
    (with-redefs [hive-carto.cartography.config/resolve-scan-scope
                  (fn [_] {:project-id "p" :project-dir "/tmp/p"})
                  hive-carto.cartography.scan/sync-source-paths!
                  (fn [_ _] {:changed? true :refreshed :config-widened})
                  hive-carto.cartography.baseline/collect-state
                  (fn [_] {:total-tracked 485 :stale-files [] :changed-count 0
                           :added-detection :ok :scope "p"})]
      (let [probe (scan-run/probe-delta "p" false)]
        (is (true? (:coverage-changed? probe)))
        (is (= {:skip? false :reason :coverage-changed} (delta/decide probe)))))))
