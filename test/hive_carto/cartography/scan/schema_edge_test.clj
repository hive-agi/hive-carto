;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.schema-edge-test
  "SCHEMA-AA-5: attached-schema satellites become first-class `:has-schema` KG
   edges at scan time. Covers the pure edge builder, the IO shell (injected
   read-fn + a real temp-file read), the `->kg-edge-tx` payload projection, and
   the scan-loop 5th collector family (present + back-compat absent)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.schema-edge :as se]
            [hive-carto.cartography.scan.edge :as edge]
            [hive-carto.cartography.scan.loop :as sloop]))

;; ---------------------------------------------------------------------------
;; Pure builder: schema-edges
;; ---------------------------------------------------------------------------

(def ^:private sats
  [{:subject "normalize" :subject-qn "shop.orders/normalize" :head-name "=>"
    :text "(m/=> normalize [:=> [:cat :string] :string])"
    :file "orders.clj" :line 7 :col 1}
   {:subject "total" :subject-qn "shop.orders/total" :head-name "fdef"
    :text "(s/fdef total :args (s/cat :x int?))"
    :file "orders.clj" :line 12 :col 1}
   {:subject "total" :subject-qn "shop.orders/total" :head-name "=>"
    :text "(m/=> total [:=> [:cat :int] :int])"
    :file "orders.clj" :line 13 :col 1}])

(deftest schema-edges-resolves-subject-and-filters-unknown
  (testing "an edge per satellite whose subject qn resolves; unresolved self-filter"
    (let [edges (se/schema-edges sats {"shop.orders/normalize" "id-n"})]
      (is (= 1 (count edges)) "only normalize resolves; total's fn is out of scope")
      (is (= "id-n" (:from (first edges))))
      (is (= :has-schema (:relation (first edges))))
      (is (= "shop.orders/normalize" (:schema-subject (first edges)))))))

(deftest schema-edges-per-subject-index-is-stable
  (testing "two satellites on one subject get distinct, subject-local ids"
    (let [edges (se/schema-edges sats {"shop.orders/normalize" "id-n"
                                       "shop.orders/total"     "id-t"})
          tos   (into #{} (map :to) edges)]
      (is (= 3 (count edges)))
      (is (contains? tos "schema:shop.orders/normalize#0"))
      (is (contains? tos "schema:shop.orders/total#0"))
      (is (contains? tos "schema:shop.orders/total#1")
          "second satellite on total is #1, not a collision")
      (is (= 3 (count tos)) "every :to id is unique"))))

(deftest schema-edges-carries-full-payload
  (testing "text/head/subject ride the edge map"
    (let [e (first (se/schema-edges sats {"shop.orders/normalize" "id-n"}))]
      (is (= "=>" (:schema-head e)))
      (is (= "(m/=> normalize [:=> [:cat :string] :string])" (:schema-text e)))
      (is (= :schema-attached (:source-type e)))
      (is (= 1.0 (:confidence e))))))

(deftest schema-edges-carry-the-satellite-coordinates
  (testing "the satellite's own file/line/col ride the edge, so it is addressable"
    (let [e (first (se/schema-edges sats {"shop.orders/normalize" "id-n"}))]
      (is (= "orders.clj" (:file e)))
      (is (= 7 (:line e)))
      (is (= 1 (:col e))))))

(deftest schema-edges-link-a-satellite-written-in-another-file
  (testing "an aliased subject links to the fn's OWN ns, not the declaring file's"
    (let [src   (str "(ns shop.contracts\n"
                     "  (:require [malli.core :as m]\n"
                     "            [shop.orders :as o]))\n"
                     "(m/=> o/normalize [:=> [:cat :string] :string])\n")
          sats  (se/read-satellites {"contracts.clj" "shop.contracts"}
                                    (fn [_] src))
          edges (se/schema-edges sats {"shop.orders/normalize" "id-n"})]
      (is (= "shop.orders/normalize" (:subject-qn (first sats)))
          "the alias resolved through the ns form, not the declaring file's ns")
      (is (= 1 (count edges))
          "the cross-file satellite links instead of self-filtering on a qn nothing declares")
      (is (= "id-n" (:from (first edges))))
      (is (= "contracts.clj" (:file (first edges)))
          "the edge addresses the satellite where it is WRITTEN, not where its subject lives"))))

(deftest schema-edges-empty-on-no-satellites
  (is (= [] (se/schema-edges [] {"a/b" "id"})))
  (testing "a satellite whose subject resolved to nothing self-filters"
    (is (= [] (se/schema-edges [{:subject "b" :subject-qn nil :head-name "=>"
                                 :text "(m/=> alias/b …)" :file "x.clj" :line 1 :col 1}]
                               {"a/b" "id"})))))

;; ---------------------------------------------------------------------------
;; IO shell: read-satellites-by-ns (injected read-fn) + real file read
;; ---------------------------------------------------------------------------

(deftest read-satellites-stamps-the-file-and-skips-empty
  (testing "injected read-fn: satellites carry :file + resolved :subject-qn"
    (let [srcs {"a.clj" "(ns shop.a)\n(defn f [x] x)\n(m/=> f [:=> [:cat :any] :any])\n"
                "b.clj" nil                     ;; unreadable -> nil source
                "c.clj" "(ns shop.c)\n(defn g [] 1)\n"} ;; no satellite
          sats (se/read-satellites
                {"a.clj" "shop.a" "b.clj" "shop.b" "c.clj" "shop.c"}
                (fn [p] (get srcs p)))]
      (is (= 1 (count sats)) "only the file carrying a satellite contributes")
      (is (= "f" (:subject (first sats))))
      (is (= "shop.a/f" (:subject-qn (first sats))))
      (is (= "a.clj" (:file (first sats))) "the satellite knows where it is written"))))

(deftest collect-schema-edges-reads-a-real-file
  (testing "real slurp + all-schemas + build over a temp file"
    (let [tmp (doto (java.io.File/createTempFile "aa5-se-" ".clj") .deleteOnExit)]
      (spit tmp (str "(ns shop.real\n  (:require [malli.core :as m]))\n\n"
                     "(defn norm [s] s)\n\n(m/=> norm [:=> [:cat :string] :string])\n"))
      (let [edges (se/collect-schema-edges {(.getAbsolutePath tmp) "shop.real"}
                                           {"shop.real/norm" "real-id"})]
        (is (= 1 (count edges)))
        (is (= "real-id" (:from (first edges))))
        (is (str/includes? (:schema-text (first edges)) "(m/=> norm"))))))

;; ---------------------------------------------------------------------------
;; Projection: ->kg-edge-tx carries payload; non-schema edges unchanged
;; ---------------------------------------------------------------------------

(deftest kg-edge-tx-carries-schema-payload
  (let [now (java.util.Date.)
        tx  (edge/->kg-edge-tx now "scope"
              {:from "id-n" :to "schema:shop.orders/normalize#0" :relation :has-schema
               :source-type :schema-attached :confidence 1.0
               :schema-text "(m/=> normalize …)" :schema-head "=>"
               :schema-subject "shop.orders/normalize"})]
    (is (= "(m/=> normalize …)" (:kg-edge/schema-text tx)))
    (is (= "=>" (:kg-edge/schema-head tx)))
    (is (= "shop.orders/normalize" (:kg-edge/schema-subject tx)))
    (is (= :has-schema (:kg-edge/relation tx)))))

(deftest kg-edge-tx-omits-schema-keys-for-plain-edges
  (testing "a plain call edge projects with NO :kg-edge/schema-* keys (regression guard)"
    (let [tx (edge/->kg-edge-tx (java.util.Date.) "scope"
               {:from "a" :to "b" :relation :depends-on :source-type :automated :confidence 0.95})]
      (is (not (contains? tx :kg-edge/schema-text)))
      (is (not (contains? tx :kg-edge/schema-head)))
      (is (not (contains? tx :kg-edge/schema-subject))))))

;; ---------------------------------------------------------------------------
;; Scan-loop: the 5th collector family (present + back-compat absent)
;; ---------------------------------------------------------------------------

(defn- base-deps [written]
  {:pull-batch-fn   (constantly nil)          ;; skip PHASE A -> empty all-ids
   :embed-fn        (constantly {})
   :mem-check-fn    (constantly {:level :ok})
   :write-edges-fn  (fn [edges] (swap! written into edges)
                      {:committed (count edges) :requested (count edges)})
   :collect-call-fn  (constantly [])
   :collect-proto-fn (constantly [])
   :collect-mxo-fn   (constantly [])
   :collect-edn-fn   (constantly [])
   :n-batches 1})

(deftest scan-core-collects-and-counts-schema-family
  (let [written (atom [])
        deps (assoc (base-deps written)
                    :collect-schema-fn
                    (constantly [{:from "id" :to "schema:a/b#0" :relation :has-schema
                                  :source-type :schema-attached :confidence 1.0
                                  :schema-text "(m/=> b …)" :schema-head "=>" :schema-subject "a/b"}]))
        r (sloop/scan-project-core* deps)]
    (is (= 1 (:schema-edges r)) "the schema family is collected + counted")
    (is (= 1 (:edge-count r)) "schema edges roll into the total committed count")
    (is (some #(= :has-schema (:relation %)) @written) "the edge reached the writer")))

(deftest scan-core-schema-family-backcompat-when-absent
  (testing "no :collect-schema-fn -> 0 schema edges, no crash (default (constantly []))"
    (let [written (atom [])
          r (sloop/scan-project-core* (base-deps written))]
      (is (= 0 (:schema-edges r)))
      (is (= 0 (:edge-count r))))))
