;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.grammar-prefetch-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.ports :as ports]))

(deftest grammars-are-ready-for-both-analysis-producers
  (let [ready (atom false) observations (atom [])
        path "/proj/src/demo.clj"
        data {:var-defs [{:ns 'demo :name 'f :file (str "file://" path)}] :call-graph []}
        resolve-kondo (fn [_] (swap! observations conj [:kondo @ready])
                        {:var-defs [] :call-graph []})
        result
        (scan/scan-project!
         {:scope "demo"
          :kondo-union-opts {:resolve-fn resolve-kondo}
          :ports
          {:scope-resolver-fn (fn [_] {:project-id "demo" :project-dir "/proj"})
           :source-path-sync (reify ports/ISourcePathSync (-sync-source-paths! [_ _ _] nil))
           :file-probe (reify ports/IFileProbe
                         (-exists? [_ _] true)
                         (-project-has-clj-sources? [_ _] true)
                         (-list-source-files [_ _ _] [path])
                         (-list-edn-files [_ _] []))
           :lsp-data-fn (fn [_] (swap! observations conj [:lsp @ready]) data)
           :sidecar-degradation-fn (constantly nil)
           :remap-fn (fn [& _] identity)
           :call-site-usages-fn (constantly [])
           :content-hash-fn (constantly "hash")
           :dependency-entries-fn (constantly [])
           :register-grammars-fn (fn [_] (reset! ready true))
           :collectors-fn (fn [_] {:collect-call-fn (constantly [])
                                   :collect-proto-fn (constantly [])
                                   :collect-mxo-fn (constantly [])})
           :parser-pool-fn (constantly :test)
           :parser-submit-fn (fn [_ files]
                              (mapv (fn [[fp _]] {:adt/variant :result/ok :file fp :entries {}}) files))
           :parser-drain-fn identity
           :embed-fn (fn [& _] {})
           :mem-check-fn (constantly {:level :ok})
           :edge-writer-fn (fn [& _] {:requested 0 :committed 0})
           :transactor-present-fn (constantly true)
           :store-hashes-fn (fn [& _] {})
           :reap-stale-files-fn (fn [& _] {})
           :reconcile-fn (constantly 0)
           :reconcile-snippets-fn (constantly 0)}})]
    (is (= :ok (get-in result [:kondo-union :status])))
    (is (seq @observations))
    (is (every? second @observations)
        "Neither the sidecar stand-in nor the prefetch sees unregistered grammar")))
