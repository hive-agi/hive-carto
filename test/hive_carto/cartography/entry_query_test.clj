;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.entry-query-test
  "Contract for the ONE tag-query over the :carto slot.

   Four namespaces had their own `query-memory`, and unlike `try-resolve` and
   `extract-tag` they were NOT accidental copies: each differed on purpose.
   This namespace pins every one of those differences AS AN OPTION, so the
   merge is provably behaviour-preserving rather than a flatten.

   The differences that had to survive:

     read.resolve      queries WITHOUT content and hydrates the one row it
                       selects — forcing content on would multiply a 100-row
                       candidate read by the payload of 99 discarded rows
     bridges           fans out over the scope BUCKET, because a snippet
                       answers only to the spelling it was indexed under
     read.resolve      :project-ids OR-filter for multi-scope search
     update-callers    answers nil, not [], and defaults :limit to 500

   Every query here runs against an INJECTED `:query-fn`; nothing touches a
   store."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.entry-query :as eq]))

(defn- recorder
  "Answer [calls-atom query-fn]; the fn records every opts map it received
   and returns `rows` (default one row per call, tagged with the scope)."
  ([] (recorder nil))
  ([rows]
   (let [calls (atom [])]
     [calls (fn [opts]
              (swap! calls conj opts)
              (if (some? rows)
                rows
                [{:id (str "row-" (or (:project-id opts) "none"))}]))])))

;; ---------------------------------------------------------------------------
;; Scope strategy — three modes, and the precedence between them
;; ---------------------------------------------------------------------------

(deftest single-scope-is-the-default
  (let [[calls qfn] (recorder)]
    (eq/query-entries ["carto"] {:project-id "p" :query-fn qfn})
    (is (= 1 (count @calls)))
    (is (= "p" (:project-id (first @calls))))
    (is (nil? (:project-ids (first @calls))))))

(deftest project-ids-becomes-an-or-filter-and-beats-single
  (let [[calls qfn] (recorder)]
    (eq/query-entries ["carto"] {:project-id  "ignored"
                                 :project-ids ["a" "b"]
                                 :query-fn    qfn})
    (is (= 1 (count @calls)) "an OR-filter is ONE query, not one per id")
    (is (= ["a" "b"] (:project-ids (first @calls))))
    (is (nil? (:project-id (first @calls)))
        "single-scope must not also be sent, or the store sees two predicates")))

(deftest an-empty-project-ids-degrades-to-single-scope
  (testing "it must not become an unfiltered query over every project"
    (doseq [empty-ish [[] nil ["" "   "]]]
      (let [[calls qfn] (recorder)]
        (eq/query-entries ["carto"] {:project-id "p" :project-ids empty-ish
                                     :query-fn qfn})
        (is (= "p" (:project-id (first @calls))) (str "for " (pr-str empty-ish)))
        (is (nil? (:project-ids (first @calls))))))))

(deftest scopes-are-read-in-one-query-in-spelling-order
  ;; A snippet answers only to the spelling it was indexed under, so every
  ;; spelling is read; one :project-ids OR-query reads them all.
  (let [[calls qfn] (recorder [{:id "c" :project-id "alias"}
                               {:id "a" :project-id "raw"}
                               {:id "b" :project-id "canonical"}])
        rows (eq/query-entries ["carto"] {:scopes ["raw" "canonical" "alias"]
                                          :limit 5 :query-fn qfn})]
    (is (= 1 (count @calls)) "one round-trip, not one per spelling")
    (is (= ["raw" "canonical" "alias"] (:project-ids (first @calls))))
    (is (= 15 (:limit (first @calls))) "each spelling may still fill the limit")
    (is (= ["a" "b" "c"] (mapv :id rows)) "an earlier spelling's rows answer first"))
  (testing "a projection keeps :project-id, which the ordering reads"
    (let [[calls qfn] (recorder [])]
      (eq/query-entries ["carto"] {:scopes ["a" "b"] :output-fields [:id]
                                   :query-fn qfn})
      (is (some #{:project-id} (:output-fields (first @calls)))))))

(deftest a-file-tag-query-fans-out-one-query-per-spelling
  ;; file: tag variants depend on the one scope's root, so these stay per-spelling.
  (let [[calls qfn] (recorder)
        rows (eq/query-entries ["carto" "file:src/a.clj"] {:scopes ["raw" "alias"]
                                                           :query-fn qfn})]
    (is (= ["raw" "alias"] (mapv :project-id @calls)))
    (is (= 2 (count rows)))))

(deftest the-fan-out-dedupes-and-respects-the-limit
  (let [[_ qfn] (recorder [{:id "same"} {:id "same"} {:id "other"}])]
    (is (= [{:id "same"} {:id "other"}]
           (vec (eq/query-entries ["carto"] {:scopes ["a" "b"] :query-fn qfn})))
        "identical rows from two spellings are ONE entry"))
  (testing "and the limit truncates the merged result, not just each query"
    (let [[_ qfn] (recorder [{:id "a"} {:id "b"} {:id "c"}])]
      (is (= 2 (count (eq/query-entries ["carto"] {:scopes ["x" "y"] :limit 2
                                                   :query-fn qfn})))))))

(deftest scopes-beat-both-other-modes
  (let [[calls qfn] (recorder)]
    (eq/query-entries ["carto"] {:project-id "single" :project-ids ["a"]
                                 :scopes ["bucket"] :query-fn qfn})
    (is (= ["bucket"] (mapv :project-id @calls))
        "a one-spelling bucket is a plain single-scope read")
    (is (nil? (:project-ids (first @calls))))))

;; ---------------------------------------------------------------------------
;; Content — the expensive option, off by default
;; ---------------------------------------------------------------------------

(deftest content-is-opt-in
  (testing "omitted by default, so the facade's own default (false) applies"
    (let [[calls qfn] (recorder)]
      (eq/query-entries ["carto"] {:project-id "p" :query-fn qfn})
      (is (not (contains? (first @calls) :include-content?))
          "read.resolve reads 100 candidates and hydrates ONE — forcing
           content on would fetch the payload of 99 rows it discards")))
  (testing "and passed through when a caller reads :content"
    (let [[calls qfn] (recorder)]
      (eq/query-entries ["carto"] {:project-id "p" :include-content? true
                                   :query-fn qfn})
      (is (true? (:include-content? (first @calls)))))))

;; ---------------------------------------------------------------------------
;; The empty answer — [] for callers that fold, nil for one that discriminates
;; ---------------------------------------------------------------------------

(deftest a-query-that-ran-and-matched-nothing-is-always-empty
  (testing "NOT :on-error's value — collapsing the two would make 'the store
            is down' indistinguishable from 'this namespace has no forms'"
    (let [[_ none] (recorder [])]
      (is (= [] (eq/query-entries ["carto"] {:project-id "p" :query-fn none})))
      (is (= [] (eq/query-entries ["carto"] {:project-id "p" :on-error :nil
                                             :query-fn none}))))))

(deftest a-facade-that-did-not-answer-is-distinguishable-from-empty
  (let [boom (fn [_] (throw (ex-info "store down" {})))]
    (testing "unreachable"
      (is (nil? (eq/query-entries ["carto"] {:project-id "p" :query-fn nil})))
      (is (= [] (eq/query-entries ["carto"] {:project-id "p" :query-fn nil
                                             :on-error :empty}))))
    (testing "throwing — absorbed, never propagated"
      (is (nil? (eq/query-entries ["carto"] {:project-id "p" :query-fn boom})))
      (is (= [] (eq/query-entries ["carto"] {:project-id "p" :query-fn boom
                                             :on-error :empty}))))
    (testing "and the two outcomes really are different values"
      (let [[_ none] (recorder [])]
        (is (not= (eq/query-entries ["carto"] {:project-id "p" :query-fn none})
                  (eq/query-entries ["carto"] {:project-id "p" :query-fn boom}))
            "empty is [], failure is nil — a caller can tell them apart")))))

;; ---------------------------------------------------------------------------
;; Defaults the call sites relied on
;; ---------------------------------------------------------------------------

(deftest the-default-limit-is-200-and-is-overridable
  (let [[calls qfn] (recorder)]
    (eq/query-entries ["carto"] {:project-id "p" :query-fn qfn})
    (is (= 200 (:limit (first @calls)))))
  (let [[calls qfn] (recorder)]
    (eq/query-entries ["carto"] {:project-id "p" :limit 500 :query-fn qfn})
    (is (= 500 (:limit (first @calls)))
        "update-callers read 500; that is a call-site option, not a new default")))

(deftest tags-reach-the-facade-as-a-vector
  (let [[calls qfn] (recorder)]
    (eq/query-entries '("carto" "ns:a.b") {:project-id "p" :query-fn qfn})
    (is (= ["carto" "ns:a.b"] (:tags (first @calls))))))

;; ---------------------------------------------------------------------------
;; The facade spelling has ONE site
;; ---------------------------------------------------------------------------

(deftest the-facade-entry-point-resolves
  (testing "a rename of query-entries must fail HERE, not silently degrade
            every caller to the unreachable-facade branch"
    (is (some? (requiring-resolve eq/facade-sym)))))
