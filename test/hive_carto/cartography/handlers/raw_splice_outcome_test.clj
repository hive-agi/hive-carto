;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.raw-splice-outcome-test
  "What a landed raw splice still owes once its file lock is released
   (CARTO-APPLY-TIMEOUT-LIE, review round 2, finding 1): the KG re-projection
   its journal deferred is PERFORMED by the post-write pass, after the lock is
   free, and clears the commit's owed marker only when it succeeds; a failed
   one leaves the commit owed for `commit/reconcile-unreprojected-commits!`.

   After the lock, too, the candidate diagnostic judges the bytes the write
   landed, never a re-read of the file (finding 4).

   The post-write ports are bindings, a recording function where a test
   inspects the call; nothing is redefined."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-test.isolation :as iso]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.cartography.test-support.carto-isolation]
            [hive-carto.cartography.test-support.post-write :as pw]
            [hive-carto.cartography.test-support.raw-splice-source :as src]))

(use-fixtures
  :each
  (iso/with-isolations :carto)
  pw/with-post-write-store)

(defn- owed-commit-ids []
  (set (map :commit/id (store/commits-owing-reprojection))))

(deftest deferred-reprojection-runs-after-the-lock-is-free-and-clears-the-marker
  ;; Fails on c7dc92f: its post-write pass ran only the snippet index and
  ;; cleared the owed marker without ever re-projecting the KG.
  (let [{:keys [file] :as source} (src/source-in-own-dir)
        calls   (atom [])
        entered (promise)
        resume  (promise)]
    (try
      (let [edit (binding [post-write/*reindex-timeout-ms* 100
                           post-write/*reproject-kg!*
                           (fn [files scope]
                             (swap! calls conj [files scope])
                             (deliver entered true)
                             @resume)]
                   (future (src/splice! file)))]
        (try
          (is (true? (deref entered 10000 false))
              "the post-write pass performs the deferred KG re-projection")
          (testing "while it runs, the file lock is free and the commit is owed"
            (binding [fg/*lock-timeout-ms* 50]
              (is (true? (fg/with-file-locks [file] true))))
            (is (= 1 (count (owed-commit-ids)))))
          (let [answer (src/payload (deref edit 5000 nil))]
            (testing "the answer stops at its deadline and calls nothing indexed"
              (is (true? (:applied? answer)))
              (is (true? (:ok? answer)))
              (is (false? (:reindexed? answer)))
              (is (true? (:reindex-pending answer))))
            (deliver resume {:snippets 1 :edges 2 :errors []})
            (pw/await-passes!)
            (testing "a truthy re-projection clears exactly that commit's marker"
              (is (= [[[file] "raw-splice-test"]] @calls))
              (is (= src/repaired (slurp file)))
              (is (not (contains? (owed-commit-ids) (:commit-id answer))))))
          (finally (deliver resume nil) (deref edit 10000 nil))))
      (finally (src/discard! source)))))

(deftest a-failed-reprojection-leaves-the-commit-owed-for-reconcile
  (doseq [[label port] [["answers nil" (fn [_files _scope] nil)]
                        ["throws" (fn [_files _scope]
                                    (throw (ex-info "scan exploded" {})))]]]
    (let [{:keys [file] :as source} (src/source-in-own-dir)]
      (try
        (let [answer (src/payload (binding [post-write/*reproject-kg!* port]
                                    (src/splice! file)))]
          (pw/await-passes!)
          (testing label
            (is (true? (:applied? answer)) "the write landed")
            (is (true? (:ok? answer)) "a landed write is ok whatever its index did")
            (is (false? (:reindexed? answer)))
            (is (str/includes? (:reindex-error answer)
                               "its commit stays owed for reconcile"))
            (is (str/includes? (:next answer)
                               (str "carto sync scope=raw-splice-test paths=[" file "]")))
            (is (contains? (owed-commit-ids) (:commit-id answer))
                "the commit stays on reconcile-unreprojected-commits!'s work list")))
        (finally (src/discard! source))))))

(deftest the-candidate-is-judged-from-the-landed-bytes-not-a-disk-re-read
  ;; Review round 2, finding 4. Once the lock is released another writer's
  ;; bytes may be on disk; the candidate diagnostic must judge the bytes THIS
  ;; write landed. The index port stands in for that writer. Fails on
  ;; c7dc92f, which judged (slurp file) after the index ran.
  (let [{:keys [file] :as source} (src/source-in-own-dir)]
    (try
      (let [answer (src/payload
                    (binding [post-write/*reindex-file!*
                              (fn [_]
                                (spit file "(ns broken)\n(defn x [] [1 2")
                                {:ok? true})]
                      (src/splice! file)))]
        (is (true? (:applied? answer)))
        (is (= {:valid? true} (:candidate-diagnostic answer))))
      (finally (src/discard! source)))))
