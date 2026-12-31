;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-support.post-write
  "Fixture for tests that land an edit through the post-write pass: a fresh
   in-memory action-algebra store, the post-write ports bound to stubs that
   touch no index, and every pass the test submitted awaited BEFORE the store
   is torn down. A pass outlives the handler call that submitted it; left
   running, it would clear its marker in the next test's store."
  (:require [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.carto-editing.post-write :as post-write]))

(defn index-stub
  "Single-file index port stub: answers ok without touching a store."
  [{:keys [file scope]}]
  {:ok? true :mode :single-file :file file :scope scope})

(defn reprojection-stub
  "KG re-projection port stub: answers done without scanning."
  [_files _scope]
  {:snippets 0 :edges 0 :errors []})

(defn await-passes!
  "Block until every post-write pass the running test submitted has finished,
   at most 10 s each. A pass that failed already reported it in its outcome."
  []
  (doseq [task (some-> post-write/*post-write-tasks* deref)]
    (try (deref task 10000 nil)
         (catch Exception _reported-by-its-outcome nil))))

(defn with-post-write-store
  "Fixture: a fresh in-memory store, stub ports, and every post-write pass
   collected and awaited before the store is reset."
  [test-fn]
  (store/reset-for-test!)
  (store/set-db-path! (store/make-mem-config (str (java.util.UUID/randomUUID))))
  (store/ensure-conn!)
  (binding [post-write/*reindex-file!*    index-stub
            post-write/*reproject-kg!*    reprojection-stub
            post-write/*post-write-tasks* (atom [])
            ;; Suites written before CWF-1 assert the settled pass in the
            ;; answer: they run the opt-in :wait-kg? path. The CWF-1
            ;; acceptance tests bind it back to false.
            post-write/*wait-kg?*         true]
    (try
      (test-fn)
      (finally
        (await-passes!)
        (store/reset-for-test!)))))
