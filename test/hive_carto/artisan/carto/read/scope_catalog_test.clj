;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.scope-catalog-test
  "The id->info naming map is read projected, every row, once per scope
   write; and the endpoints of known edges are read by id, never by scroll.
   Every store read goes through an injected recording query."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.scope-catalog :as catalog]
            [hive-carto.cartography.read-model :as read-model]))

(defn- recording-query [calls rows]
  (fn [tags pid & {:as opts}]
    (swap! calls conj (assoc opts :tags tags :project-id pid))
    rows))

(def ^:private rows
  [{:id "a" :project-id "p" :tags ["carto" "qn:p.core/a"]}
   {:id "b" :tags ["carto" "qn:p.core/b"]}
   {:id "c" :project-id "p" :tags ["carto"]}])

(deftest scope-info-is-projected-complete-and-cached
  (let [scope (str "catalog-test-" (random-uuid))
        calls (atom [])
        q     (recording-query calls rows)]
    (is (= {"a" {:qn "p.core/a" :scope "p"}
            "b" {:qn "p.core/b" :scope scope}}
           (catalog/scope-info q [scope])))
    (testing "the read asks for every row, tags and project-id only"
      (is (= 1 (count @calls)))
      (is (= :all (:limit (first @calls))))
      (is (= catalog/fields (:output-fields (first @calls))))
      (is (= [scope] (:project-ids (first @calls)))))
    (testing "a second read of the unwritten scope is the cache"
      (catalog/scope-info q [scope])
      (is (= 1 (count @calls))))
    (testing "a write to the scope invalidates it"
      (read-model/note-write! scope)
      (binding [read-model/*stale-wait-ms* 60000]
        (catalog/scope-info q [scope]))
      (is (= 2 (count @calls))))))

(deftest a-store-that-did-not-answer-is-not-cached
  (let [scope (str "catalog-test-" (random-uuid))
        calls (atom 0)
        q     (fn [& _] (swap! calls inc) nil)]
    (is (nil? (catalog/scope-info q [scope])))
    (catalog/scope-info q [scope])
    (is (= 2 @calls))))

(deftest ids->qn-reads-exactly-the-ids-in-batches
  (let [asked (atom [])
        get   (fn [ids] (swap! asked conj ids)
                (keep #(when (not= "z" %) {:id % :tags [(str "qn:x/" %)]}) ids))]
    (is (= {"a" "x/a" "b" "x/b" "c" "x/c"}
           (catalog/ids->qn get ["c" "a" nil "b" "a" "z"] 2)))
    (is (= [["a" "b"] ["c" "z"]] @asked))))
