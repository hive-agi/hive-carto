;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-carto.artisan.carto.apply.read-form-edges-test
  "Regression for BUG-carto-56833509: read-form enriched callers/callees from
   the wrong store (default KG via bridges, scope-less) so it returned empty
   edge sets for live code and synthesis declared it dead. The fix routes edge
   enrichment through the scope-aware :carto-slot reader (edge-helpers), the
   same core carto_callers/carto_callees use. This locks in: (1) read-form
   threads its scope to the edge reader, and (2) a populated edge map surfaces
   as non-empty callers/callees."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.interceptors.chain :as chain]
            [hive-carto.artisan.carto.read.edge-helpers :as ehelp]
            [hive-carto.carto-editing.write-diff :as wdiff]
            [hive-carto.carto-editing.bridges :as bridges]))

(def ^:private self-id "E-self")
(def ^:private caller-edge
  {:kg-edge/from "C-1" :kg-edge/to self-id :kg-edge/relation :depends-on :kg-edge/confidence 0.9})
(def ^:private callee-edge
  {:kg-edge/from self-id :kg-edge/to "K-1" :kg-edge/relation :depends-on :kg-edge/confidence 0.9})

(deftest read-form-reads-carto-slot-with-scope
  (let [seen-scope (atom ::unset)]
    (with-redefs [wdiff/resolve-fn-name-to-location*
                  (fn [_qn _pid]
                    {:resolved/loc {:file nil :line 1 :col 1
                                    :form-text "(defn f [])" :entry-id self-id}})
                  ehelp/batch-get-edges-to
                  (fn [ids scope] (reset! seen-scope scope) {(first ids) [caller-edge]})
                  ehelp/batch-get-edges-from
                  (fn [ids _scope] {(first ids) [callee-edge]})
                  bridges/get-entry (fn [_] nil)]
      (let [r (chain/read-form "demo/f" "my-scope" :auto)]
        (testing "scope is threaded to the :carto-slot edge reader"
          (is (= "my-scope" @seen-scope)))
        (testing "populated edges surface as non-empty callers/callees (no false dead-code)"
          (is (= 1 (count (:callers r))))
          (is (= 1 (count (:callees r))))
          (is (= self-id (:entry-id r))))))))

(deftest read-form-empty-store-yields-empty-not-error
  (with-redefs [wdiff/resolve-fn-name-to-location*
                (fn [_qn _pid]
                  {:resolved/loc {:file nil :line 1 :col 1
                                  :form-text "(defn f [])" :entry-id self-id}})
                ehelp/batch-get-edges-to   (fn [_ids _scope] {})
                ehelp/batch-get-edges-from (fn [_ids _scope] {})
                bridges/get-entry (fn [_] nil)]
    (let [r (chain/read-form "demo/f" "my-scope" :auto)]
      (testing "a genuine leaf returns empty vectors, not an error"
        (is (= [] (:callers r)))
        (is (= [] (:callees r)))
        (is (nil? (:error r)))))))
