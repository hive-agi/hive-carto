;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.scan.stale-dump-heal-test
  "Locks kanban 20260629195812: a sidecar dump OLDER than .lsp/config.edn /
   deps.edn forces refresh-analysis! even when ensure-source-paths! reports
   no change (config already wide, dump predates it)."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.source-paths :as source-paths])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

;; ── pure core ────────────────────────────────────────────────────────────────

(deftest dump-stale?-decision-table
  (testing "no config files ⇒ fresh (nothing can have widened)"
    (is (false? (source-paths/dump-stale? nil [])))
    (is (false? (source-paths/dump-stale? 100 nil))))
  (testing "no dump yet + config present ⇒ stale"
    (is (true? (source-paths/dump-stale? nil [1000]))))
  (testing "config newer than dump ⇒ stale (ts is SECONDS, mtimes MILLIS)"
    (is (true? (source-paths/dump-stale? 100 [100001])))
    (is (false? (source-paths/dump-stale? 100 [100000])))
    (is (false? (source-paths/dump-stale? 100 [99999]))))
  (testing "any one newer file suffices"
    (is (true? (source-paths/dump-stale? 100 [50000 100001])))))

;; ── adapter branch ───────────────────────────────────────────────────────────

(defn- temp-project-dir []
  (let [dir (str (Files/createTempDirectory "stale-dump" (make-array FileAttribute 0)))]
    (spit (io/file dir "deps.edn") "{:paths [\"src\"]}")
    dir))

(defn- sync-adapter [{:keys [ensure-res dump-ts refreshed]}]
  (adapters/->SourcePathSync
   (fn [_] ensure-res)
   (fn [dir] (str "pid-of-" dir))
   (fn [pid] (swap! refreshed conj pid))
   (fn [_] dump-ts)))

(deftest stale-dump-forces-refresh-without-config-change
  (testing "ensure says unchanged, dump older than deps.edn ⇒ refresh + :stale-dump"
    (let [refreshed (atom [])
          dir (temp-project-dir)
          sync (sync-adapter {:ensure-res {:changed? false}
                              :dump-ts 1 ;; epoch 1s — ancient
                              :refreshed refreshed})
          res (ports/-sync-source-paths! sync "proj" dir)]
      (is (:changed? res))
      (is (= :stale-dump (:refreshed res)))
      (is (= 1 (count @refreshed))))))

(deftest fresh-dump-stays-short-circuited
  (testing "ensure unchanged + dump newer than configs ⇒ no refresh"
    (let [refreshed (atom [])
          dir (temp-project-dir)
          future-ts (+ 100000 (quot (System/currentTimeMillis) 1000))
          sync (sync-adapter {:ensure-res {:changed? false}
                              :dump-ts future-ts
                              :refreshed refreshed})
          res (ports/-sync-source-paths! sync "proj" dir)]
      (is (not (:changed? res)))
      (is (empty? @refreshed)))))

(deftest config-widening-still-refreshes
  (testing "ensure reports :changed? ⇒ refresh tagged :config-widened"
    (let [refreshed (atom [])
          dir (temp-project-dir)
          sync (sync-adapter {:ensure-res {:changed? true}
                              :dump-ts nil
                              :refreshed refreshed})
          res (ports/-sync-source-paths! sync "proj" dir)]
      (is (:changed? res))
      (is (= :config-widened (:refreshed res)))
      (is (= 1 (count @refreshed))))))

(deftest source-path-sync-has-no-clear-scan-state-seam
  (testing "d9b7c3f: sync runs inside a seeded :running scan, so SourcePathSync
            must not regain a clear-scan-state field"
    (is (= [4] (mapv count (:arglists (meta #'adapters/->SourcePathSync))))
        "positional factory takes exactly ensure/project-id/refresh/dump-ts")))