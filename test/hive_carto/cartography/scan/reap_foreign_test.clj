;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.reap-foreign-test
  "CARTO-UNIVERSE-FULL-SCAN: a FULL scan's
   `reap-stale-files!` runs the foreign-row reap, so rows for files the scope
   universe rejects, which hold no hash row of their own, leave the store.

   The end-to-end witness runs on the `universe-fixture` through the host
   ports, with no with-redefs: it fails on a base where `reap-stale-files!`
   stops at the vanished, worktree and member reaps. The trifecta covers the
   decision over injected collaborators."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :as trifecta]
            [hive-carto.cartography.scan.reap :as reap]
            [hive-carto.cartography.test-support.universe-fixture :as fx]))

(use-fixtures :each fx/with-universe-fixture)

(deftest a-full-scan-reap-leaves-no-foreign-rows
  ;; The fixture's parent index holds, under the parent's key, rows for the
  ;; nested live worktree's copy of demo.core (shout: no owned file declares
  ;; it) and for the removed worktree's file, with their hash rows. The
  ;; worktree reap sweeps what lies under a LINKED worktree whole (a full scan
  ;; re-indexes the owned forms right after); the removed worktree's rows have
  ;; no checkout, so the foreign reap is the one that names them.
  (let [{:keys [pid root store live-scope gone-scope]} fx/*fx*
        shout   (fx/row-id "demo.core/shout" pid)
        bye     (fx/row-id "demo.gone/bye" pid)
        main    (fx/row-id "demo.app/main" pid)
        summary (reap/reap-stale-files! pid root {:deleted-paths #{}})
        ids     (fx/index-ids store)]
    (testing "the rows of files outside the universe, and their hash rows, are gone"
      (is (not-any? ids [shout bye "nested-hash" "removed-hash"])))
    (testing "the parent's own rows survive"
      (is (every? ids [main "own-hash" "app-hash"])))
    (testing "another scope's rows are never touched"
      (is (every? ids [(fx/row-id "demo.core/shout" live-scope) "live-hash"
                       (fx/row-id "demo.gone/bye" gone-scope) "gone-hash"])))
    (testing "the summary counts what was reaped"
      (is (pos? (:retracted summary))))))

(deftest the-foreign-reap-runs-on-what-the-index-holds
  ;; Alone, over the fixture's untouched index: the nested copy's rows and the
  ;; removed worktree's rows go, while greet, whose one row carries the nested
  ;; tag yet is declared by an owned file, keeps its row and its edge.
  (let [{:keys [pid root store kg]} fx/*fx*
        res (reap/reap-foreign-rows! pid root)
        ids (fx/index-ids store)]
    (is (pos? (:foreign-files res)))
    (is (not-any? ids ["nested-hash" "removed-hash"
                       (fx/row-id "demo.core/shout" pid)
                       (fx/row-id "demo.gone/bye" pid)]))
    (is (contains? ids (fx/row-id "demo.core/greet" pid)) "an owned qn keeps its row")
    (is (contains? (fx/edge-ids kg) "e-main->greet") "and its edge")))

(defn- seen-deps
  "Foreign-reap collaborators: the index holds `files`, the universe reap
   answers one foreign file per candidate and records what it was handed."
  [files seen]
  {:list-fn (fn [_pid] files)
   :reap-fn (fn [pid dir candidates]
              (reset! seen [pid dir (vec candidates)])
              {:foreign-files (count candidates) :retracted (* 2 (count candidates))
               :edges-retracted 1 :hash-rows (count candidates) :deferred 0
               :rescan ["/r/src/a.clj"]})})

(trifecta/deftrifecta reap-foreign-rows-decision
  hive-carto.cartography.scan.reap/reap-foreign-rows!
  {:golden-path "test/golden/reap-foreign-rows.edn"
   :apply?      true
   :cases       {:two-files     ["p" "/r" (seen-deps ["/r/a.clj" "/r/b.clj"] (atom nil))]
                 :empty-index   ["p" "/r" (seen-deps [] (atom nil))]
                 :no-dir        ["p" nil (seen-deps ["/r/a.clj"] (atom nil))]
                 :list-down     ["p" "/r" (assoc (seen-deps ["/r/a.clj"] (atom nil))
                                                 :list-fn (fn [_] (throw (ex-info "store down" {}))))]
                 :reap-down     ["p" "/r" (assoc (seen-deps ["/r/a.clj"] (atom nil))
                                                 :reap-fn (fn [& _] (throw (ex-info "git gone" {}))))]}
   :gen         (gen/fmap (fn [files] ["p" "/r" (seen-deps (vec files) (atom nil))])
                          (gen/vector (gen/elements ["/r/a.clj" "/r/b.clj"])))
   :pred        (fn [out] (and (map? out)
                               (= #{:foreign-files :retracted :edges-retracted :hash-rows :deferred}
                                  (set (keys out)))
                               (every? nat-int? (vals out))))
   :num-tests   50
   :mutations   [[:never-reaps (fn [_ _ _] {:foreign-files 0 :retracted 0 :edges-retracted 0
                                            :hash-rows 0 :deferred 0})]
                 [:raw-passthrough (fn [_ _ _] {:foreign-files 2 :retracted 4 :edges-retracted 1
                                                :hash-rows 2 :deferred 0 :rescan ["x"]})]]})

(deftest reap-stale-files-sums-the-foreign-reap-with-the-others
  (let [res (reap/reap-stale-files!
              "p" "/r" {}
              {:vanished-fn (fn [_ _] {:deleted-files 1 :orphan-files 2 :retracted 3 :edges-retracted 4})
               :worktree-fn (fn [_ _] {:worktree-files 5 :retracted 6 :edges-retracted 7})
               :member-fn   (fn [_ _] {:member-files 1 :pending-member-files 2
                                       :pending-members ["m"] :retracted 1 :edges-retracted 1})
               :foreign-fn  (fn [_ _] {:foreign-files 3 :retracted 10 :edges-retracted 20})})]
    (is (= {:deleted-files 1 :orphan-files 2 :worktree-files 5 :member-files 1
            :pending-member-files 2 :pending-members ["m"] :foreign-files 3
            :retracted 20 :edges-retracted 32}
           res))))
