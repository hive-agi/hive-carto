;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.detectors-test
  "Scope admission for detector rows. The filter shares carto search's path
   predicate and root anchor; literal rows exercise it without an index or a
   redefined function."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.handlers.detectors :as h]
            [hive-carto.cartography.handlers.multi-search :as multi-search]
            [hive-carto.cartography.path-anchor :as anchor]))

(def ^:private main "/w/hive/hive-carto")
(def ^:private sibling "/w/hive-wt/qh3-d-structural-grep")

(defn- row [qn file]
  {:qn qn :file file :confidence 0.9 :score 1.0})

(deftest detector-rows-keep-only-the-scope-checkout
  (let [own (row "own/one" (str main "/src/own.clj"))
        foreign (row "foreign/two" (str sibling "/src/foreign.clj"))
        misplaced (row "foreign/three" (str main "-other/src/foreign.clj"))
        result (h/rows-in-scope "hive-carto" [own foreign misplaced]
                                {:root-fn (constantly main)})]
    (is (= [own] (:rows result)))
    (is (= {:outside-scope-roots 2} (:dropped result)))))

(deftest an-unresolved-root-does-not-invent-a-refusal
  (let [rows [(row "own/one" (str main "/src/own.clj"))]]
    (is (= {:rows rows :dropped {}}
           (h/rows-in-scope "unknown" rows {:root-fn (constantly nil)})))))

(deftest the-worktree-overlay-runs-before-admission
  (let [parent-row (row "parent/one" (str main "/src/parent.clj"))
        worktree-row (row "own/two" "/worktree/src/own.clj")]
    (is (= ["/worktree/src/parent.clj" "/worktree/src/own.clj"]
           (->> (h/rows-in-scope
                 "hive-carto@fix~detector-scope-roots" [parent-row worktree-row]
                 {:root-fn (constantly "/worktree")
                  :rebase (fn [rows scope]
                            (is (= "hive-carto@fix~detector-scope-roots" scope))
                            (mapv #(if (= parent-row %)
                                     (assoc % :file "/worktree/src/parent.clj")
                                     %)
                                  rows))})
                :rows
                (mapv :file))))))

(deftest scope-root-anchor-reuses-search-path-semantics
  (let [a (multi-search/scope-root-anchor
           (reify anchor/IPathAnchor
             (-root [_ _] "/resolved")
             (-exists? [_ _] true)))]
    (is (= "/literal/src" (anchor/-root a "/literal/src/")))
    (is (= "/resolved" (anchor/-root a "hive-carto")))))

(deftest the-handler-admits-detector-rows-through-its-registry-seam
  (let [key ::scope-probe
        own (row "own/one" (str main "/src/own.clj"))
        foreign (row "foreign/two" (str sibling "/src/foreign.clj"))]
    (detectors/register! key {:name "scope-probe"
                              :description "handler scope admission probe"
                              :run-fn (constantly [foreign own])})
    (try
      (binding [anchor/*anchor*
                (reify anchor/IPathAnchor
                  (-root [_ pid] (when (= "hive-carto" pid) main))
                  (-exists? [_ _] true))]
        (let [body (json/read-str
                    (:text (h/handle-carto-detect {:detector key
                                                   :scope "hive-carto"}))
                    :key-fn keyword)]
          (is (= [own] (:results body)))
          (is (= 1 (:total body)))
          (is (= 1 (:count body)))
          (is (= {:outside-scope-roots 1} (:dropped body)))
          (is (= "carto_detect" (:command body)))))
      (finally
        (detectors/unregister! key)))))

(defn- run-probe
  "Run a registered probe detector answering `rows` through the handler with
   `params`, the scope root bound to `main`; the parsed body."
  [rows params]
  (let [key ::copy-probe]
    (detectors/register! key {:name "copy-probe"
                              :description "worktree exclusion probe"
                              :run-fn (constantly rows)})
    (try
      (binding [anchor/*anchor*
                (reify anchor/IPathAnchor
                  (-root [_ pid] (when (= "hive-carto" pid) main))
                  (-exists? [_ _] true))]
        (json/read-str
         (:text (h/handle-carto-detect (merge {:detector key :scope "hive-carto"} params)))
         :key-fn keyword))
      (finally
        (detectors/unregister! key)))))

(deftest worktree-copies-under-the-scope-root-are-dropped-and-counted
  (let [own  (row "own/one" (str main "/src/own.clj"))
        copy (row "own/one" (str main "/.worktrees/feat/src/own.clj"))
        wt   (row "own/one" (str main "/hive-carto-wt/src/own.clj"))
        tst  (row "own/t" (str main "/test/own_test.clj"))]
    (testing "desired: copies go by default, test code stays"
      (let [body (run-probe [copy own wt tst] {})]
        (is (= #{own tst} (set (:results body))))
        (is (= {:worktree-copies 2} (:dropped body)))))
    (testing "desired: exclude_tests also drops test code"
      (let [body (run-probe [copy own wt tst] {:exclude_tests "true"})]
        (is (= [own] (:results body)))
        (is (= {:worktree-copies 2 :tests 1} (:dropped body)))))
    (testing "desired: include_worktrees keeps the copies"
      (is (= 4 (:total (run-probe [copy own wt tst] {:include_worktrees true})))))))

(deftest rank-by-a-metric-orders-on-that-metric-before-the-cap
  (let [m    (fn [qn cx score] {:qn qn :confidence 0.9 :score score
                                :metrics {:cyclomatic cx :nesting-depth 1}})
        a    (m "a/a" 12 3.0)
        b    (m "b/b" 30 1.2)
        c    (m "c/c" 18 2.0)
        rows [a b c]]
    (testing "desired: cyclomatic descending, then the cap"
      (is (= [b c] (:rows (h/rank-rows rows 0.0 2 :cyclomatic)))))
    (testing "desired: score is still the default for :score"
      (is (= [a c b] (:rows (h/rank-rows rows 0.0 5 :score)))))
    (testing "desired: the handler takes rank_by=\"cyclomatic\""
      (let [body (run-probe (mapv #(assoc % :file (str main "/src/x.clj")) rows)
                            {:rank_by "cyclomatic" :limit "2"})]
        (is (= ["b/b" "c/c"] (mapv :qn (:results body))))))
    (testing "undesired: an unknown rank_by accepted"
      (is (re-find #"Invalid rank_by"
                   (:text (h/handle-carto-detect {:detector "complexity" :rank_by "loc"})))))))
