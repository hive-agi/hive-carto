;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-project-ports-trifecta-test
  "Full-scan parser-pool and persistence effects run through injected ports."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan.ports :as scan-ports]
            [hive-carto.cartography.scan :as scan]))

(def ^:private file-path "/proj/src/demo/core.clj")

(defn full-scan-through-ports
  "Observe a full scan with no live parser workers, LSP, GPU, or index."
  [form-count]
  (let [calls (atom [])
        entries (into {} (map (fn [n] [(str "demo.core/f" n)
                                      {:type "snippet" :tags ["ns:demo.core"]}])
                              (range form-count)))
        ports {:scope-resolver-fn (fn [_] {:project-id "demo" :project-dir "/proj"})
               :source-path-sync (reify scan-ports/ISourcePathSync
                                   (-sync-source-paths! [_ _ _] nil))
               :sync-carto-roots-fn (fn [_] nil)
               :file-probe (reify scan-ports/IFileProbe
                             (-exists? [_ _] true)
                             (-project-has-clj-sources? [_ _] true)
                             (-list-source-files [_ _ _] [])
                             (-list-edn-files [_ _] []))
               :lsp-data-fn (fn [_] {:var-defs [{:ns 'demo.core :name 'f0
                                                 :file (str "file://" file-path)}]
                                      :call-graph []})
               :remap-fn (fn [_ _ _] identity)
               :call-site-usages-fn (constantly [])
               :content-hash-fn (constantly "hash")
               :dependency-entries-fn (constantly [])
               :register-grammars-fn (fn [_] nil)
               :collectors-fn (fn [_]
                                {:collect-call-fn (constantly [])
                                 :collect-proto-fn (constantly [])
                                 :collect-mxo-fn (constantly [])})
               :parser-pool-fn (fn [] (swap! calls conj :pool) :test-pool)
               :parser-submit-fn (fn [pool files]
                                   (swap! calls conj [:submit pool (vec files)])
                                   (mapv (fn [[fp _]]
                                           {:adt/variant :result/ok
                                            :file fp :entries entries}) files))
               :parser-drain-fn identity
               :embed-fn (fn [batch _]
                           (swap! calls conj [:embed (count batch)])
                           (into {} (map (fn [[qn _]] [qn (str "id:" qn)]) batch)))
               :mem-check-fn (constantly {:level :ok})
               :edge-writer-fn (fn [edges _]
                                 (swap! calls conj [:write (count edges)])
                                 {:requested (count edges) :committed (count edges)})
               :transactor-present-fn (constantly true)
               :store-hashes-fn (fn [hashes _] (swap! calls conj [:hashes (count hashes)]) {})
               :reap-stale-files-fn (fn [_ _ _] {})
               :reconcile-fn (constantly 0)
               :reconcile-snippets-fn (constantly 0)}
        result (scan/scan-project!
                {:scope "demo" :ports ports
                 :kondo-union-opts {:resolve-fn (fn [_] {:call-graph [] :var-defs []})}})]
    {:files (:files result)
     :snippets (:snippets result)
     :hashes (:hashes result)
     :calls (vec (filter (fn [call] (or (= call :pool)
                                       (and (vector? call) (#{:submit :embed :hashes} (first call)))))
                         @calls))}))

(deftrifecta full-scan-parser-pool-ports
  hive-carto.cartography.scan-project-ports-trifecta-test/full-scan-through-ports
  {:golden-path "test/golden/cartography/scan-project-ports.edn"
   :cases {:one 1 :many 3}
   :gen (gen/choose 1 5)
   :pred (fn [{:keys [files snippets hashes calls]}]
           (and (= 1 files) (pos? snippets) (= 1 hashes)
                (= [:pool :submit :embed :hashes] (mapv #(if (vector? %) (first %) %) calls))))
   :property-type :pred
   :num-tests 20
   :mutations [["pool-not-used"
                (fn [_] {:files 1 :snippets 0 :hashes 0 :calls []})]
               ["hashes-not-certified"
                (fn [_] {:files 1 :snippets 1 :hashes 0 :calls [:pool :submit :embed :hashes]})]]})
