;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.vectordb-facade-contract-test
  "Contract-driven facets for the :carto snippet facade `vectordb-facade`.

   The pure id helpers carry trifectas from their own contracts. The store
   surface runs against hive-spi's in-memory stub store, installed through
   the runtime port (`ports/with-ports`, no with-redefs), so each read and
   write is exercised on a real IMemoryStore, plus the store-absent refusal."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.vectordb-facade :as vf]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.stub :as stub]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: distinct-ids keeps the first occurrence of each id, in order.
(hst/deftrifecta-from-schema distinct-ids-keeps-first-occurrences
  vf/distinct-ids
  {:in  [:cat [:maybe [:vector {:gen/max 8} [:maybe [:string {:gen/elements ["a" "b" "c"]}]]]]]
   :out (cio/out #'vf/distinct-ids)
   :rel (fn [[ids] out] (= out (vec (distinct ids))))
   :golden-path "test/golden/carto/vectordb-distinct-ids.edn"
   :n-cases 6
   :num-tests 300})

;; THEOREM: content-hash is a deterministic SHA-256 hex digest.
(hst/deftrifecta-from-schema content-hash-is-deterministic
  vf/content-hash
  {:in  [:cat [:or [:string {:gen/elements ["" "x" "(defn a [])"]}] :nil]]
   :out (cio/out #'vf/content-hash)
   :rel (fn [[c] out] (= out (vf/content-hash c)))
   :golden-path "test/golden/carto/vectordb-content-hash.edn"
   :n-cases 4
   :num-tests 100})

(deftest generated-ids-are-timestamped-and-unique
  (let [ids (repeatedly 50 vf/generate-id)]
    (is (every? #(re-matches #"\d{14}-[0-9a-f]{8}" %) ids))
    (is (= 50 (count (set ids))))))

(deftest store-absent-refuses-by-name
  (ports/clear!)
  (is (false? (vf/available?)))
  (let [e (try (vf/get-entry-by-id "x") nil (catch clojure.lang.ExceptionInfo e e))]
    (is (= :carto/store-unavailable (:error (ex-data e))))))

(deftest stub-store-round-trip
  (let [store (stub/create-store)]
    (ports/with-ports {:memory/store (fn [_slot] store)}
      (is (true? (vf/available?)))
      (let [id  (vf/index-memory-entry! {:type "snippet" :content "x" :tags ["carto" "qn:a/b"] :project-id "p"})
            ids (vf/index-memory-entries! [{:type "snippet" :content "y" :tags ["carto"] :project-id "p"}])]
        (is (string? id))
        (is (= 1 (count ids)))
        (testing "reads"
          (is (= id (:id (vf/get-entry-by-id id))))
          (is (= #{id (first ids)} (set (map :id (vf/get-entries-by-ids [id (first ids) nil])))))
          (is (= [] (vf/get-entries-by-ids [nil nil])))
          (is (= 2 (vf/count-entries :tags ["carto"])))
          (is (= 2 (count (vf/query-entries :tags ["carto"] :limit 5))))
          (is (= id (:id (vf/find-duplicate "snippet" (vf/content-hash "x")))))
          (is (false? (vf/distinct-values-capable?))))
        (testing "writes and deletes"
          (is (= {:requested 2 :deleted 2 :deleted-ids [id "nope"] :failed []}
                 (vf/delete-entries! [id "nope" id])))
          (is (nil? (vf/get-entry-by-id id)))
          (is (= {:count 0 :deleted-ids []} (vf/cleanup-expired!))))))))

(deftest-contract-coverage every-vectordb-facade-fn-is-contracted
  {:paths  ["src/hive_carto/cartography/vectordb_facade.clj"]
   :exempt {}})
