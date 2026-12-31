;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.cross-ns-bare-keys-test
  "Coverage for the :cross-ns-bare-keys detector: key-read extraction, the
   cross-namespace confirmation over injected in-memory files, ranking, test
   exclusion, and registration."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.all]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.cross-ns-bare-keys :as x]))

;; =============================================================================
;; Fixture: three namespaces, in memory
;; =============================================================================

(def ^:private files
  {"/p/src/acme/orders.clj"
   (str "(ns acme.orders)\n"
        "(defn ->order [id sku] {:id id :sku sku :status :new})\n"
        "(defn ->local [a] {:alpha a :beta 2})\n"
        "(defn own-read [o] (:alpha o))\n")

   "/p/src/acme/billing.clj"
   (str "(ns acme.billing (:require [acme.orders :as o]))\n"
        "(defn charge [order] (str (:id order) (get order :sku)))\n")

   "/p/src/acme/shipping.clj"
   (str "(ns acme.shipping)\n"
        "(defn ship [{:keys [id status]}] [id status])\n")

   "/p/test/acme/orders_test.clj"
   (str "(ns acme.orders-test)\n"
        "(defn t [o] (:beta o))\n")})

(def ^:private seam
  {:list-files  (fn [_] (sort (keys files)))
   :read-source files})

(defn- rows [params] (x/run-fn (merge {:scope "p"} params) seam))

(defn- row-named [rs qn] (first (filter #(= qn (:qn %)) rs)))

;; =============================================================================
;; Key reads
;; =============================================================================

(deftest key-reads-covers-invocation-get-get-in-and-destructuring
  (is (= #{:a :b :c :d :e}
         (x/key-reads '(fn [{:keys [d e]}]
                         [(:a m) (:b m 0) (get m :c) (get-in m [:a :zz])])))))

(deftest key-reads-ignores-qualified-and-ns-clauses
  (is (= #{} (x/key-reads '(do (:x/y m) (get m ::q) (:require [a.b])))))
  (testing "a keyword in a map literal is construction, not a read"
    (is (= #{} (x/key-reads '{:a 1 :b 2})))))

;; =============================================================================
;; Confirmation
;; =============================================================================

(deftest keeps-a-producer-read-in-other-namespaces
  (let [r (row-named (rows {}) "acme.orders/->order")]
    (is (some? r))
    (is (= {:id ["acme.billing" "acme.shipping"]
            :sku ["acme.billing"]
            :status ["acme.shipping"]}
           (:cross-ns-keys r)))
    (is (= ["acme.billing" "acme.shipping"] (:consumer-nses r)))
    (is (= 0.7 (:confidence r)))
    (is (= [:orders/id :orders/sku :orders/status] (:suggested-keys r)))))

(deftest drops-a-producer-read-only-in-its-own-namespace
  (is (nil? (row-named (rows {}) "acme.orders/->local"))))

(deftest test-readers-are-skipped-unless-asked
  (testing "default: the test ns reading :beta does not confirm ->local"
    (is (nil? (row-named (rows {}) "acme.orders/->local"))))
  (testing ":include-tests? true lets the test ns confirm it"
    (let [r (row-named (rows {:include-tests? true}) "acme.orders/->local")]
      (is (= {:beta ["acme.orders-test"]} (:cross-ns-keys r))))))

(deftest every-row-is-detector-canonical
  (doseq [r (rows {:include-tests? true})]
    (is (string? (:qn r)))
    (is (string? (:file r)))
    (is (integer? (:line r)))
    (is (string? (:reason r)))
    (is (<= 0.0 (:confidence r) 1.0))))

(deftest confidence-rises-per-reader-and-caps
  (is (= 0.6 (x/confidence-of 1)))
  (is (= 0.9 (x/confidence-of 4)))
  (is (= 0.9 (x/confidence-of 40))))

(deftest ranking-is-confidence-desc
  (let [rs (rows {:include-tests? true})]
    (is (= (sort-by (comp - :confidence) rs) rs))))

;; =============================================================================
;; Gates
;; =============================================================================

(deftest blank-scope-and-bad-sources-yield-nothing
  (is (= [] (x/run-fn {} seam)))
  (is (= [] (x/run-fn {:scope "  "} seam)))
  (is (= [] (x/run-fn {:scope "p"} {:list-files (fn [_] ["/a.clj"])
                                    :read-source (fn [_] "(ns a) (def broken {:a 1")})))
  (is (= [] (x/facts->rows [nil nil]))))

;; =============================================================================
;; Registration
;; =============================================================================

(deftest registers-itself-via-the-hub
  (let [entry (core/get-detector :cross-ns-bare-keys)]
    (is (some? entry))
    (is (ifn? (:run-fn entry)))
    (is (contains? (into #{} (map :name) (core/list-detectors))
                   "cross-ns-bare-keys"))))
