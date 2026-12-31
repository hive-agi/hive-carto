;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.neighbors-test
  "Contract for the shared :depends-on neighbor primitive under carto-callers,
   carto-callees, and KGSource. Redefs the resolve + edge-fetch + edge->row seams
   so direction dispatch, miss (nil), and empty ([]) are pinned without a KG."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.neighbors :as nb]))

(defn- dep-edge [k v conf] {k v :kg-edge/relation :depends-on :kg-edge/confidence conf})

(deftest neighbor-rows-direction-and-shape
  (with-redefs [edges/edge->row (fn [nid conf _] {:qn nid :file (str "/" nid ".clj") :confidence conf})
                edges/batch-get-edges-to
                (fn [_ _] {"e1" [(dep-edge :kg-edge/from "in-A" 0.9)
                                 (dep-edge :kg-edge/from "in-B" 0.8)]})
                edges/batch-get-edges-from
                (fn [_ _] {"e1" [(dep-edge :kg-edge/to "out-A" 0.7)]})]
    (let [resolve-fn (fn [_ _] {:entry-ids ["e1"]})]
      (testing ":in projects incoming edges' :from as caller rows"
        (let [rows (nb/neighbor-rows :in {:qn "x/y" :scope "s"} resolve-fn)]
          (is (= #{"in-A" "in-B"} (set (map :qn rows))))
          (is (= #{0.9 0.8} (set (map :confidence rows))))))
      (testing ":out projects outgoing edges' :to as callee rows"
        (let [rows (nb/neighbor-rows :out {:qn "x/y" :scope "s"} resolve-fn)]
          (is (= ["out-A"] (map :qn rows)))
          (is (= [0.7] (map :confidence rows))))))))

(deftest neighbor-rows-prefetch-replaces-per-id-reads
  ;; One batch read for every neighbour; edge->row (the per-id read) is only
  ;; the fallback for an id the batch did not return.
  (let [per-id-reads (atom [])
        prefetch-ids (atom nil)]
    (with-redefs [edges/prefetch-entries
                  (fn [ids]
                    (reset! prefetch-ids (set ids))
                    {"in-A" {:id "in-A" :tags ["qn:a/fn-a"]}})
                  edges/edge->row
                  (fn [nid conf _]
                    (swap! per-id-reads conj nid)
                    {:qn nid :id nid :confidence conf})
                  edges/batch-get-edges-to
                  (fn [_ _] {"e1" [(dep-edge :kg-edge/from "in-A" 0.9)
                                   (dep-edge :kg-edge/from "in-B" 0.8)]})]
      (let [rows (nb/neighbor-rows :in {:qn "x/y" :scope "s"} (fn [_ _] {:entry-ids ["e1"]}))]
        (is (= #{"in-A" "in-B"} @prefetch-ids) "every neighbour id is prefetched")
        (is (= ["in-B"] @per-id-reads) "only the id missing from the batch is read per-id")
        (is (= {"in-A" "a/fn-a" "in-B" "in-B"}
               (into {} (map (juxt :id :qn)) rows))
            "a prefetched entry is projected through entry->row (qn from its tag)")))))

(deftest neighbor-rows-miss-is-nil
  (testing "an unresolved qn yields nil (miss), distinct from an empty neighbor set"
    (is (nil? (nb/neighbor-rows :in {:qn "no/thing" :scope "s"} (fn [_ _] nil))))))

(deftest neighbor-rows-empty-is-vector
  (testing "a resolved qn with no depends-on edges yields [] (not nil)"
    (with-redefs [edges/batch-get-edges-to (fn [_ _] {"e1" []})]
      (is (= [] (nb/neighbor-rows :in {:qn "x/y" :scope "s"} (fn [_ _] {:entry-ids ["e1"]})))))))
