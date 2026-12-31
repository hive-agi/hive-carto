;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb.write-embed-test
  "What a snippet batch does when the embedder fails: the entries it embedded
   are written, the others answer nil, and none of them is handed to the store
   to be embedded alone."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.embed-cache :as embed-cache]
            [hive-carto.cartography.vectordb-facade :as vf]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.stub :as stub]))

(use-fixtures :each
  (fn [t] (embed-cache/clear!) (try (t) (finally (embed-cache/clear!)))))

(defn- snippets [n]
  (mapv (fn [i] {:type "snippet" :content (str "(defn f" i " [])")
                 :tags ["carto" (str "qn:a/f" i)] :project-id "p"})
        (range n)))

(defn- vectors [texts] (mapv (constantly [1.0 0.0]) texts))

(defn- fails-on
  "Bulk embedder that throws on its `k`th call. -> [calls-atom embed-fn]."
  [k]
  (let [calls (atom 0)]
    [calls (fn [_type texts]
             (if (= k (swap! calls inc))
               (throw (ex-info "Embedding chain ran out of time" {}))
               (vectors texts)))]))

(deftest an-overloaded-embedder-is-not-asked-again-form-by-form
  (let [store        (stub/create-store)
        [calls bulk] (fails-on 2)
        n            (* 3 embed-cache/chunk-size)]
    (ports/with-ports {:memory/store (fn [_slot] store) :embedding/embed-batch bulk}
      (let [ids (vf/index-memory-entries! (snippets n))]
        (is (= n (count ids)) "one answer per entry, in order")
        (is (every? string? (take embed-cache/chunk-size ids)) "what was embedded is written")
        (is (every? nil? (drop embed-cache/chunk-size ids)))
        (is (= 2 @calls))
        (is (= embed-cache/chunk-size (vf/count-entries :tags ["carto"]))
            "nothing without a vector reached the store")
        (testing "the next pass writes the rest"
          (is (every? string? (vf/index-memory-entries! (snippets n)))))))))

(deftest a-single-entry-whose-embedding-fails-answers-nil
  (let [store    (stub/create-store)
        [_ bulk] (fails-on 1)]
    (ports/with-ports {:memory/store (fn [_slot] store) :embedding/embed-batch bulk}
      (is (nil? (vf/index-memory-entry! (first (snippets 1)))))
      (is (= 0 (vf/count-entries :tags ["carto"])))
      (is (string? (vf/index-memory-entry! (first (snippets 1))))))))

(deftest with-no-embedder-the-store-decides
  (doseq [[label port] {"no port" {} "a port that routes none" {:embedding/embed-batch (constantly nil)}}]
    (testing label
      (let [store (stub/create-store)]
        (ports/with-ports (merge {:memory/store (fn [_slot] store)} port)
          (is (every? string? (vf/index-memory-entries! (snippets 3)))))))))

(deftest an-entry-with-nothing-to-embed-does-not-cost-the-others-their-vector
  (let [store (stub/create-store)
        sent  (atom [])]
    (ports/with-ports {:memory/store (fn [_slot] store)
                       :embedding/embed-batch (fn [_type texts] (swap! sent into texts) (vectors texts))}
      (is (= 3 (count (vf/index-memory-entries!
                       (assoc-in (snippets 3) [1 :content] "")))))
      (is (= ["(defn f0 [])" "(defn f2 [])"] @sent)))))
