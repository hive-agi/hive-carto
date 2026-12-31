;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.baseline-test
  "Unit tests for baseline classification — the Promote layer of auto-sync.

   `classify` is pure: state-map → strategy descriptor. Tests cover the
   three strategy branches (cold, warm-fresh, warm-stale) plus deleted-file
   accounting and the predicate helpers."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.baseline :as baseline]
            [hive-carto.cartography.query]
            [hive-carto.cartography.scan.capability :as capability]))

;; =============================================================================
;; classify — pure
;; =============================================================================

(deftest classify-cold-empty-baseline
  (testing "no tracked files → :cold"
    (let [state {:total-tracked 0 :stale-files [] :changed-count 0
                 :scope         "fresh-scope"}
          out   (baseline/classify state)]
      (is (= :cold (:strategy out)))
      (is (= 0 (:baseline out)))
      (is (= 0 (:stale out)))
      (is (= "fresh-scope" (:scope out))))))

(deftest classify-cold-nil-fields
  (testing "missing totals default to 0 and stay :cold"
    (let [out (baseline/classify {:scope "x"})]
      (is (= :cold (:strategy out)))
      (is (= 0 (:baseline out)))
      (is (= 0 (:stale out))))))

(deftest classify-warm-fresh
  (testing "baseline present, no changes → :warm-fresh"
    (let [out (baseline/classify
                {:total-tracked 42 :stale-files [] :changed-count 0
                 :scope         "warm"})]
      (is (= :warm-fresh (:strategy out)))
      (is (= 42 (:baseline out)))
      (is (= 0 (:stale out))))))

(deftest classify-warm-stale-modified
  (testing "modified files → :warm-stale"
    (let [out (baseline/classify
                {:total-tracked 10
                 :stale-files   [{:file "a.clj" :change :modified}
                                 {:file "b.clj" :change :modified}]
                 :changed-count 2
                 :scope         "warm"})]
      (is (= :warm-stale (:strategy out)))
      (is (= 10 (:baseline out)))
      (is (= 2 (:stale out)))
      (is (= 0 (:deleted out))))))

(deftest classify-warm-stale-with-deletions
  (testing "deleted files counted separately"
    (let [out (baseline/classify
                {:total-tracked 5
                 :stale-files   [{:file "x.clj" :change :modified}
                                 {:file "y.clj" :change :deleted}
                                 {:file "z.clj" :change :deleted}]
                 :changed-count 3
                 :scope         "scope"})]
      (is (= :warm-stale (:strategy out)))
      (is (= 3 (:stale out)))
      (is (= 2 (:deleted out))))))

(deftest classify-derives-changed-count-when-missing
  (testing "missing :changed-count falls back to (count :stale-files)"
    (let [out (baseline/classify
                {:total-tracked 7
                 :stale-files   [{:file "a" :change :modified}]
                 :scope         "x"})]
      (is (= :warm-stale (:strategy out)))
      (is (= 1 (:stale out))))))

(deftest classify-derives-baseline-from-stored-hashes-when-missing
  (testing ":total-tracked absent but hashes present is WARM, not cold"
    (let [d (baseline/classify {:stored-hashes {"a.clj" "h1" "b.clj" "h2"}
                                :stale-files   [{:file "a.clj" :change :modified}]})]
      (is (= :warm-stale (:strategy d)))
      (is (= 2 (:baseline d)))))
  (testing "neither key present is still cold"
    (is (= :cold (:strategy (baseline/classify {}))))))

;; =============================================================================
;; collect-state — single IO call (mocked)
;; =============================================================================

(deftest collect-state-attaches-scope
  (testing "scope is threaded through onto raw query-stale output"
    (with-redefs [hive-carto.cartography.query/query-stale
                  (fn [{:keys [scope]}]
                    {:total-tracked 3 :stale-files [] :changed-count 0
                     :_called-with  scope})]
      ;; The scan-result reader is INJECTED, never defaulted, so this test
      ;; cannot reach the shared Datalevin store. The default arity resolves
      ;; `handlers.core/scan-state-snapshot`, which OPENS that store.
      (let [out (baseline/collect-state (constantly nil) {:scope "my-scope"})]
        (is (= 3 (:total-tracked out)))
        (is (= "my-scope" (:scope out)))
        (is (= "my-scope" (:_called-with out)))
        (is (nil? (:edge-classes out))
            "no scan result is UNKNOWN, never an empty stamp"))
      (testing "a stored result's stamp is carried onto the state"
        (let [out (baseline/collect-state
                   (constantly {:edge-classes [:call-edges]})
                   {:scope "my-scope"})]
          (is (= #{:call-edges} (:edge-classes out)))))
      (testing "a result carrying NO stamp reads as an empty one — an observed
                absence, which is what makes the escalation fire"
        (let [out (baseline/collect-state (constantly {:snippets 1}) {:scope "s"})]
          (is (= #{} (:edge-classes out))))))))

;; =============================================================================
;; classify-scope — composed (Collect ∘ Promote)
;; =============================================================================

(deftest classify-scope-cold-fresh-scope
  (testing "uninstrumented scope → :cold"
    (with-redefs [hive-carto.cartography.query/query-stale
                  (fn [_] {:total-tracked 0 :stale-files [] :changed-count 0})]
      ;; Both collaborators injected — the default arity would open the shared
      ;; Datalevin store through the scan-state seam.
      (is (= :cold (:strategy (baseline/classify-scope (constantly nil)
                                                       {:scope "new"})))))))

(deftest classify-scope-warm-stale
  (testing "scope with stale files → :warm-stale"
    (with-redefs [hive-carto.cartography.query/query-stale
                  (fn [_] {:total-tracked 20
                           :stale-files   [{:file "a.clj" :change :modified}]
                           :changed-count 1})]
      ;; A CURRENT stamp, so the routing question under test is the stale-file
      ;; one and not the capability escalation.
      (is (= :warm-stale
             (:strategy (baseline/classify-scope
                         (constantly {:edge-classes capability/current})
                         {:scope "x"})))))))

;; =============================================================================
;; Predicates
;; =============================================================================

(deftest predicates-match-strategy
  (let [cold     {:strategy :cold}
        wfresh   {:strategy :warm-fresh}
        wstale   {:strategy :warm-stale}
        unknown  {:strategy :something-else}]
    (testing "cold?"
      (is (baseline/cold? cold))
      (is (not (baseline/cold? wfresh))))
    (testing "warm-stale?"
      (is (baseline/warm-stale? wstale))
      (is (not (baseline/warm-stale? cold))))
    (testing "warm-fresh?"
      (is (baseline/warm-fresh? wfresh))
      (is (not (baseline/warm-fresh? wstale))))
    (testing "known-strategy? guards default-arm dispatch"
      (is (baseline/known-strategy? cold))
      (is (baseline/known-strategy? wfresh))
      (is (baseline/known-strategy? wstale))
      (is (not (baseline/known-strategy? unknown))))))
