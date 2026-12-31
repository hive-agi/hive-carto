;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.embed-fanout-test
  "A bulk embed that fails is the end of it: the store, which embeds an entry
   that comes without a vector, is not handed the batch to embed one by one."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-carto.cartography.embed-cache :as embed-cache]
            [hive-carto.cartography.vectordb-facade :as vf]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.stub :as stub]))

(use-fixtures :each
  (fn [t] (embed-cache/clear!) (try (t) (finally (embed-cache/clear!)))))

(deftest a-failed-bulk-embed-is-not-repeated-once-per-snippet
  (let [singles (atom 0)
        bulks   (atom 0)
        store   (stub/create-store {:embedder (fn [_] (swap! singles inc) [1.0 0.0])})
        entries (mapv (fn [i] {:type "snippet" :content (str "(defn f" i " [])")
                               :tags ["carto"] :project-id "p"})
                      (range 24))]
    (ports/with-ports {:memory/store (fn [_] store)
                       :embedding/embed-batch
                       (fn [_ _] (swap! bulks inc) (throw (ex-info "queue full" {})))}
      (is (= (repeat 24 nil) (vf/index-memory-entries! entries)))
      (is (= 1 @bulks))
      (is (= 0 @singles)))))
