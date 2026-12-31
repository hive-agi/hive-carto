;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-alias-invalidation-test
  "Wiring lock: both scan entrypoints must fire the read-path bucket-cache
   invalidation on completion.

   A scan writes edges under new :kg-edge/scope values; without the Push hook
   the read-path alias bucket cache (scope/alias-set) stays warmed on the
   pre-scan universe, so carto_callers/implements/caller-count silently return
   0 on the just-scanned scope. These tests spy on `scope/invalidate-on-scan!`
   and drive a real scan (LSP data stubbed empty so the pipeline reaches
   completion without a backend), asserting the hook fired — the spy-on-facade
   RED shape for silent-skip bugs. Pre-wiring, the spy stays 0."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scope :as scope]
            [hive-carto.cartography.config :as ccfg]
            [hive-contracts.registry :as contracts]))

(defn- spy-scan
  "Run `scan-thunk` with `invalidate-on-scan!` spied and LSP data stubbed
   empty. Returns the vector of argument lists the hook was called with."
  [scan-thunk]
  (let [calls (atom [])]
    (with-redefs [scope/invalidate-on-scan! (fn [& args] (swap! calls conj (vec args)) 0)
                  contracts/resolve-lsp-data (fn [_] {:var-defs [] :call-graph [] :ns-graph []})
                  ccfg/resolve-scope-or-pwd (fn [_] "scan-invalidation-test-scope")]
      (scan-thunk))
    @calls))

(deftest full-scan-invalidates-bucket-cache
  (testing "scan-project! fires invalidate-on-scan! once, for the scanned project only"
    (is (= [["scan-invalidation-test-scope"]]
           (spy-scan #(scan/scan-project! {:scope "scan-invalidation-test-scope"})))
        "full scan must Push a bucket-cache invalidation exactly once, naming its project")))

(deftest incremental-scan-invalidates-bucket-cache
  (testing "scan-files! fires invalidate-on-scan! once, for the scanned project only"
    (is (= [["scan-invalidation-test-scope"]]
           (spy-scan #(scan/scan-files! {:scope "scan-invalidation-test-scope"
                                         :files ["/nonexistent/a.clj"]})))
        "incremental scan must Push a bucket-cache invalidation exactly once, naming its project")))

(comment
  (clojure.test/run-tests 'hive-carto.cartography.scan-alias-invalidation-test))
