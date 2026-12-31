;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.search-macro-generated-test
  "The `macro-generated` projection.

   The indexer already records that a var was emitted by a macro rather than
   written: `macro-generated` plus `defined-by:<macro-qn>`. The search
   projection dropped both, so every consumer had to re-derive the fact from
   `:type` — which cannot work, because a defrecord constructor and a
   defprotocol method are both indexed as a plain `def`.

   Measured on acme-orders: 5 such rows (`->X`, `map->X`, and three protocol
   methods); on hive-carto, 268.

   The store boundary is stubbed — `resolve/query-memory` and
   `resolve/resolve-scope` are injected, so no qdrant and no file IO."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.artisan.carto.read.search-locations :as locations]))

;; Roots are data, not the checkout's location (see search-locations).
(use-fixtures :each locations/hermetic-locations)

(defn- entry [qn tags]
  {:id qn :project-id "acme-orders"
   :tags (into ["carto" "ns:acme.orders.port" "vis:public" "lang:clj"
                (str "qn:" qn) (str "name:" (subs qn (inc (.indexOf ^String qn "/"))))
                "file:/r/src/acme/orders/port.clj" "line:7"]
               tags)})

(def ^:private pool
  [;; a var no one wrote: defprotocol emitted it, and it is indexed as `def`
   (entry "acme.orders.port/fetch"
          ["form:def" "defined-by:clojure.core/defprotocol" "macro-generated"])
   ;; the same shape from the other generator
   (entry "acme.orders.store-impl/->DatahikeOrderStore"
          ["form:def" "defined-by:clojure.core/defrecord" "macro-generated"])
   ;; an ORDINARY def that also carries defined-by: — 167 of these in
   ;; hive-carto. `defined-by:` alone must not mark a row as generated.
   (entry "acme.orders.util/rate-table"
          ["form:def" "defined-by:clojure.core/def"])
   ;; and one with no provenance tags at all
   (entry "acme.orders.util/total-cents" ["form:defn"])])

(defn- rows []
  (with-redefs [resolve/query-memory
                (fn [tags _pid & {:keys [limit] :or {limit 200}}]
                  (let [ts (set tags)]
                    (into [] (comp (filter #(every? (set (:tags %)) ts)) (take limit)) pool)))
                resolve/resolve-scope
                (constantly {:pid "acme-orders" :scopes ["acme-orders"]})]
    (into {} (map (juxt :qn identity))
          (search/carto-search {:scope "acme-orders" :ns-pattern "" :limit 50}))))

(deftest a-var-a-macro-emitted-is-marked-as-such
  (testing "the projection carries the indexer's own provenance instead of
            forcing every consumer to guess it from :type — which cannot
            work, since both generators emit a plain `def`"
    (let [r (rows)]
      (is (= "def" (:type (get r "acme.orders.port/fetch")))
          "precondition: form type does not distinguish it")
      (is (= "def" (:type (get r "acme.orders.store-impl/->DatahikeOrderStore"))))
      (is (true? (:macro-generated? (get r "acme.orders.port/fetch"))))
      (is (true? (:macro-generated? (get r "acme.orders.store-impl/->DatahikeOrderStore")))))))

(deftest the-emitting-macro-is-named-not-just-flagged
  (testing "a boolean says a row was excluded; the macro qn says WHY, and the
            two generators need different explanations to a reader"
    (let [r (rows)]
      (is (= "clojure.core/defprotocol" (:defined-by (get r "acme.orders.port/fetch"))))
      (is (= "clojure.core/defrecord"
             (:defined-by (get r "acme.orders.store-impl/->DatahikeOrderStore")))))))

(deftest defined-by-alone-does-not-mark-a-row-generated
  (testing "ordinary defs carry defined-by:clojure.core/def|declare|defn — 167
            of them in hive-carto. Keying on that tag's PRESENCE would exclude
            real code from every dead-code report"
    (let [r (rows)]
      (is (nil? (:macro-generated? (get r "acme.orders.util/rate-table"))))
      (is (nil? (:macro-generated? (get r "acme.orders.util/total-cents")))))))

(deftest an-ordinary-row-keeps-its-exact-shape
  (testing "the new keys are ABSENT, not false, on a row that is not generated
            — so no existing consumer sees a widened map"
    (let [r (get (rows) "acme.orders.util/total-cents")]
      (is (= #{:qn :file :line :type :visibility} (set (keys r)))))))
