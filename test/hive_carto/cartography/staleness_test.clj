;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.staleness-test
  "an earlier bug report: carto query results must carry a cheap
   staleness marker {:stale? :files-changed :last-scan} derived from stored
   per-file hashes vs disk (no rescan).

   Acceptance:
     * a scope with a changed-on-disk file → :stale? true, files-changed > 0
     * a fresh scope                        → the NEGATIVE marker :stale? false
     * an unscanned scope (no hashes)       → nil (unknown ≠ fresh)

   DIP: the store/hash collaborators are injected into `QueryStalenessProbe`
   (stale-fn + last-scan-fn), so tests construct the record with stub fns — no
   with-redefs on the concrete `query/query-stale` or on the store."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.staleness :as staleness]
            [hive-carto.cartography.handlers.kg-queries :as h]))

;; A stub query-stale: returns the canned summary regardless of scope.
(defn- stale-fn* [summary] (fn [_] summary))

;; =============================================================================
;; 1. QueryStalenessProbe — the DIP seam, exercised with injected collaborators
;; =============================================================================

(deftest changed-on-disk-scope-is-stale
  (testing "changed-count > 0 → :stale? true + files-changed > 0 + last-scan"
    (let [probe (staleness/->QueryStalenessProbe
                 (stale-fn* {:total-tracked 5 :changed-count 2})
                 (constantly 1730000000000))]
      (is (= {:stale? true :files-changed 2 :last-scan 1730000000000}
             (staleness/-report probe "hive-knowledge"))))))

(deftest the-probe-reports-every-changed-file
  (testing "-report no longer truncates: `scoped` decides what an answer names"
    (let [files (vec (for [i (range 15)] {:file (str "/r/f" i ".clj") :change :modified}))
          probe (staleness/->QueryStalenessProbe
                 (stale-fn* {:total-tracked 20 :changed-count 15 :stale-files files})
                 (constantly 1))]
      (is (= files (:stale-files (staleness/-report probe "s"))))
      (is (= 10 (count (:stale-files (staleness/marker probe "s"))))
          "the 2-arity marker keeps the old 10-file hint"))))

(deftest fresh-scope-carries-negative-marker
  (testing "changed-count 0 with tracked files → :stale? false (NOT absence)"
    (let [probe (staleness/->QueryStalenessProbe
                 (stale-fn* {:total-tracked 5 :changed-count 0})
                 (constantly 42))
          rep   (staleness/-report probe "hive-knowledge")]
      (is (false? (:stale? rep)))
      (is (= 0 (:files-changed rep)))
      (is (contains? rep :stale?) "the negative marker is PRESENT, not omitted"))))

(deftest unscanned-scope-is-unknown-nil
  (testing "no stored hashes (total-tracked 0) → nil, distinct from :stale? false"
    (let [probe (staleness/->QueryStalenessProbe
                 (stale-fn* {:total-tracked 0 :changed-count 0})
                 (constantly 42))]
      (is (nil? (staleness/-report probe "hive-knowledge"))))))

;; =============================================================================
;; 2. marker — best-effort wrapper never throws
;; =============================================================================

(deftest marker-never-throws
  (testing "a throwing probe collapses to nil, never propagates out of a query"
    (let [boom (staleness/->QueryStalenessProbe
                (fn [_] (throw (ex-info "store down" {})))
                (constantly 0))]
      (is (nil? (staleness/marker boom "hive-knowledge"))))))

(deftest marker-forwards-injected-report
  (testing "marker returns the probe's report verbatim (2-arity injection)"
    (let [probe (reify staleness/StalenessProbe
                  (-report [_ _] {:stale? true :files-changed 9 :last-scan 7}))]
      (is (= {:stale? true :files-changed 9 :last-scan 7}
             (staleness/marker probe "any-scope"))))))

(def ^:private twelve-stale
  {:stale? true :files-changed 12 :last-scan 7
   :stale-files (vec (for [i (range 12)]
                       {:file (str "/repo/src/acme/f" i ".clj") :change :modified}))})

(deftest scoped-without-an-answer-keeps-the-scope-wide-hint
  (testing "nil answer-files names the first max-named files and counts the rest"
    (let [m (staleness/scoped twelve-stale nil)]
      (is (= staleness/max-named-stale-files (count (:stale-files m))))
      (is (= 2 (:stale-files-truncated m)))
      (is (= 12 (:files-changed m)) "the count stays exact")
      (is (not (contains? m :answer-stale?))))))

(deftest scoped-names-only-the-stale-files-the-answer-cites
  (testing "an answer citing one stale file (root-relative) names just that one"
    (let [m (staleness/scoped twelve-stale ["src/acme/f11.clj" "src/acme/fresh.clj"])]
      (is (true? (:answer-stale? m)))
      (is (= [{:file "/repo/src/acme/f11.clj" :change :modified}] (:stale-files m)))
      (is (not (contains? m :stale-files-truncated)))
      (is (= {:stale? true :files-changed 12} (select-keys m [:stale? :files-changed]))
          "the scope-wide verdict and count are kept"))))

(deftest scoped-says-the-answer-is-fresh-when-it-cites-no-stale-file
  (testing "unrelated changed files are counted, never listed"
    (let [m (staleness/scoped twelve-stale ["src/acme/fresh.clj"])]
      (is (false? (:answer-stale? m)))
      (is (not (contains? m :stale-files))))))

(deftest scoped-does-not-claim-fresh-when-the-probe-could-not-name-every-file
  (testing "a report that withheld files, or named none, cannot clear the answer"
    (is (not (contains? (staleness/scoped (assoc twelve-stale :stale-files-truncated 3) ["x.clj"])
                        :answer-stale?)))
    (is (not (contains? (staleness/scoped {:stale? true :files-changed 2} ["x.clj"])
                        :answer-stale?))))
  (testing "a fresh scope clears every answer"
    (is (false? (:answer-stale? (staleness/scoped {:stale? false :files-changed 0} ["x.clj"]))))))

(deftest scoped-does-not-match-a-file-by-a-partial-segment
  (testing "core.clj does not cite /repo/src/acme/score.clj"
    (is (false? (:answer-stale?
                 (staleness/scoped {:stale? true :files-changed 1
                                    :stale-files [{:file "/repo/src/acme/score.clj" :change :modified}]}
                                   ["core.clj"]))))))

(deftest handler-helper-scopes-the-marker-to-the-answer
  (testing "kg-queries staleness-marker names only the answer's stale files"
    (let [probe (reify staleness/StalenessProbe (-report [_ _] twelve-stale))]
      (is (= {:stale-files ["src/acme/f3.clj"]}
             (#'h/staleness-marker {:staleness-probe probe} "s" ["src/acme/f3.clj"])))
      (is (nil? (#'h/staleness-marker {:staleness-probe probe} "s" ["src/acme/fresh.clj"]))
          "an unaffected answer carries no marker")))
  (testing "the answer-files delay is not forced on a fresh scope"
    (let [probe  (reify staleness/StalenessProbe
                   (-report [_ _] {:stale? false :files-changed 0}))
          forced (atom false)]
      (is (nil? (#'h/staleness-marker {:staleness-probe probe} "s"
                                      (delay (reset! forced true) ["x.clj"]))))
      (is (false? @forced))))
  (testing "a throwing probe yields nil"
    (let [probe (reify staleness/StalenessProbe
                  (-report [_ _] (throw (ex-info "down" {}))))]
      (is (nil? (#'h/staleness-marker {:staleness-probe probe} "s" ["x.clj"]))))))

(deftest answer-marker-is-quiet-for-an-unaffected-answer
  (testing "changed files the answer does not cite produce no marker"
    (is (nil? (staleness/answer-marker twelve-stale ["/repo/src/acme/fresh.clj"] "/repo"))))
  (testing "a fresh or unknown report produces no marker"
    (is (nil? (staleness/answer-marker {:stale? false :files-changed 0} ["x.clj"] "/repo")))
    (is (nil? (staleness/answer-marker nil ["x.clj"] "/repo"))))
  (testing "a partial segment does not cite a file"
    (is (nil? (staleness/answer-marker
               {:stale? true :files-changed 1
                :stale-files [{:file "/repo/src/acme/score.clj" :change :modified}]}
               ["core.clj"] "/repo")))))

(deftest answer-marker-names-only-affected-files-relative
  (testing "absolute answer files are made relative to root"
    (is (= {:stale-files ["src/acme/f1.clj" "src/acme/f2.clj"]}
           (staleness/answer-marker twelve-stale
                                    ["/repo/src/acme/f2.clj" "/repo/src/acme/f1.clj"
                                     "/repo/src/acme/fresh.clj" "/repo/src/acme/f1.clj"]
                                    "/repo/"))))
  (testing "a root-relative answer file keeps its own spelling"
    (is (= {:stale-files ["src/acme/f11.clj"]}
           (staleness/answer-marker twelve-stale ["src/acme/f11.clj"] nil))))
  (testing "a changed file outside root stays absolute"
    (is (= {:stale-files ["/repo/src/acme/f0.clj"]}
           (staleness/answer-marker twelve-stale ["/repo/src/acme/f0.clj"] "/elsewhere"))))
  (testing "more than max-named affected files are capped and counted"
    (let [m (staleness/answer-marker twelve-stale
                                     (map :file (:stale-files twelve-stale)) "/repo")]
      (is (= staleness/max-named-stale-files (count (:stale-files m))))
      (is (= 2 (:stale-files-truncated m))))))

(deftest answer-marker-flags-changes-it-could-not-check
  (testing "a report that names no files cannot clear the answer"
    (is (= {:unnamed-changes 2}
           (staleness/answer-marker {:stale? true :files-changed 2} ["x.clj"] "/repo"))))
  (testing "withheld files are reported when nothing named is cited"
    (is (= {:unnamed-changes 3}
           (staleness/answer-marker (assoc twelve-stale :stale-files-truncated 3)
                                    ["x.clj"] "/repo"))))
  (testing "a cited file wins over the unnamed count"
    (is (= {:stale-files ["src/acme/f4.clj"]}
           (staleness/answer-marker (assoc twelve-stale :stale-files-truncated 3)
                                    ["/repo/src/acme/f4.clj"] "/repo")))))

;; =============================================================================
;; 3. Handler wiring — the injected probe reaches the query handler's marker
;;    helper (store-free: the stub probe short-circuits the real store).
;; =============================================================================

(deftest handler-helper-honors-injected-probe
  (testing "kg-queries staleness-marker uses the caller-injected :staleness-probe"
    (let [probe (reify staleness/StalenessProbe
                  (-report [_ _] {:stale? true :files-changed 3 :last-scan 11}))]
      (is (= {:stale? true :files-changed 3 :last-scan 11}
             (#'h/staleness-marker {:staleness-probe probe} "hive-knowledge"))))))

(deftest handler-helper-uses-the-installed-probe
  (testing "with no injected probe, the handler reads the INSTALLED one, never
            a hard-coded default (the bypass that re-hashed every scope per read)"
    (let [previous @@#'staleness/installed
          probe    (reify staleness/StalenessProbe
                     (-report [_ _] {:stale? false :files-changed 0 :last-scan 5}))]
      (try
        (staleness/install-probe! probe)
        (is (= {:stale? false :files-changed 0 :last-scan 5}
               (#'h/staleness-marker {} "hive-knowledge")))
        (finally
          (reset! @#'staleness/installed previous))))))

;; =============================================================================
;; 4. index-health — the health of the INDEX an answer came from
;;    (an earlier bug report, an earlier design decision)
;; =============================================================================

(defn- health-probe
  "ScanStateIndexProbe over a canned scan-state map — no store, no scan."
  [state]
  (staleness/->ScanStateIndexProbe (fn [_pid] state)))

(deftest source-only-scan-reports-a-degraded-index
  (testing "a scan that indexed source-only reports :degraded? true and the 0
            call-edges that make relation queries answer BLIND"
    ;; A degraded scan zeroes ONLY the call family; proto/edn/schema/render
    ;; edges still commit, so :edges stays positive while :call-edges is 0.
    ;; The fixture carries both so reading the wrong key cannot pass.
    (let [rep (staleness/-index-health
               (health-probe {:status      :done
                              :finished-at 1730000000000
                              :result      {:snippets 900 :files 120
                                            :edges 350 :call-edges 0
                                            :degraded :source-only
                                            :warnings ["Analysis failed for hive-knowledge: sidecar exit code 1 — indexed source-only: no call-graph edges"]}})
               "hive-knowledge")]
      (is (true? (:degraded? rep)))
      (is (= 0 (:call-edges rep))
          "must report the CALL family, not the total edge count")
      (is (= 1730000000000 (:last-scan rep))))))

(deftest a-providers-crashed-scan-reports-a-degraded-index
  (testing "the polyglot tier's crash verdict rides the SAME :degraded key the
            Clojure tier uses for :source-only — one health verdict, read by
            the presence of a REASON, not by one specific value"
    ;; A polyglot scan whose only provider crashed stores a result with
    ;; :degraded :providers-crashed and no :call-edges. `could not look` at a
    ;; language must report degraded, never a healthy empty index.
    (let [rep (staleness/-index-health
               (health-probe {:status      :error
                              :finished-at 1730000000000
                              :result      {:snippets 0 :files 0 :edges 0
                                            :degraded :providers-crashed
                                            :warnings ["goast: host-failed"]}})
               "ClojureWasm")]
      (is (true? (:degraded? rep))
          "a crashed provider is a degraded index, not a fresh empty one")
      (is (= :providers-crashed (:degraded rep))
          "the reason is carried, so a reader knows WHICH blindness")
      (is (= 1730000000000 (:last-scan rep))))))

(deftest healthy-scan-carries-the-negative-report
  (testing "a clean scan says :degraded? FALSE — present, not omitted"
    (let [rep (staleness/-index-health
               (health-probe {:status :done :finished-at 42
                              :result {:snippets 900 :files 120
                                       :edges 5200 :call-edges 4711}})
               "hive-knowledge")]
      (is (false? (:degraded? rep)) "the negative report is PRESENT")
      (is (= 4711 (:call-edges rep))
          "must report the CALL family, not the total edge count"))))

(deftest never-finalized-scan-is-unknown-nil
  (testing "no finalized scan result → nil (unknown), distinct from :degraded? false"
    (is (nil? (staleness/-index-health (health-probe nil) "hive-knowledge")))
    (is (nil? (staleness/-index-health (health-probe {:status :running}) "hive-knowledge"))
        "a scan in flight has no result yet — unknown, never healthy")))

(deftest a-delta-gate-skip-is-unknown-not-healthy
  (testing "a skipped scan cannot answer for the index the previous scan left"
    ;; scan/delta/skipped-result is a :result map with zeroed counters and NO
    ;; :degraded key. Read naively it says {:degraded? false :call-edges 0} —
    ;; an affirmative bill of health for an index that may still be blind.
    (is (nil? (staleness/-index-health
               (health-probe {:status      :done
                              :finished-at 99
                              :result      {:files 0 :snippets 0 :edges 0
                                            :errors [] :warnings []
                                            :skipped :up-to-date}})
               "hive-knowledge"))
        "a skip is UNKNOWN health, never a negative report")))

(deftest index-health-never-throws
  (testing "a throwing probe collapses to nil, never propagates out of a query"
    (let [boom (staleness/->ScanStateIndexProbe
                (fn [_] (throw (ex-info "kg down" {}))))]
      (is (nil? (staleness/index-health boom "hive-knowledge"))))))

(deftest index-health-forwards-injected-report
  (testing "index-health returns the injected probe's report verbatim (DIP seam)"
    (let [probe (reify staleness/IndexHealthProbe
                  (-index-health [_ _] {:degraded? true :call-edges 0 :last-scan 7}))]
      (is (= {:degraded? true :call-edges 0 :last-scan 7}
             (staleness/index-health probe "any-scope"))))))
