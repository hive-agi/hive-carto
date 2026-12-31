;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.search-stale-catalog-test
  "Card [CARTO-READ-LATENCY] 20261120195421-428c37a7: a carto-search issued
   while its scope's catalog is being rebuilt answers from the previous
   catalog, marked :catalog-stale?, and does not wait for the rebuild.

   Hermetic: the runtime ports supply an in-memory store whose whole-scope
   scroll can be held on a gate, standing in for a slow rescroll."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]))

(use-fixtures :each (fn [t] (read-model/clear!) (t) (read-model/clear!)))

(defn- entry [qn]
  {:id         (str (cid/canonical-id-for qn "s"))
   :project-id "s"
   :tags       ["carto" (str "ns:" (namespace (symbol qn))) (str "qn:" qn)
                (str "name:" (name (symbol qn))) "form:defn" "vis:public"
                "lang:clj" "file:/r/src/demo/core.clj" "line:3"]})

(defn- gated-store
  "An IMemoryStore over the entries in `pool`. While `gate` holds a promise,
   every query waits for it, as a slow rescroll of the scope would."
  [pool gate scrolls]
  (reify memory/IMemoryStore
    (query-entries [_ {:keys [tags limit]}]
      (swap! scrolls inc)
      (when-let [g @gate] @g)
      (into [] (comp (filter #(every? (set (:tags %)) tags)) (take (or limit 200)))
            @pool))))

(defn- search [store params]
  (ports/with-ports
    {:memory/store (fn [_slot] store)
     :kg/resolve-project-id identity}
    (binding [anchor/*anchor* (reify anchor/IPathAnchor
                                (-root [_ _] "/r")
                                (-exists? [_ _] true))
              search/*worktree-dirs* (constantly [])]
      (let [{:keys [value]} (cerr/capture-run-results #(search/carto-search params))]
        {:qns  (vec (sort (map :qn value)))
         :meta (:ok (cerr/result-of value))}))))

(def ^:private params {:scope "s" :ns-pattern "demo" :limit 50})

(deftest a-read-during-the-rebuild-answers-from-the-previous-catalog
  (let [pool    (atom [(entry "demo.core/old")])
        gate    (atom nil)
        scrolls (atom 0)
        store   (gated-store pool gate scrolls)]
    (is (= ["demo.core/old"] (:qns (search store params))) "the first read builds the catalog")
    (swap! pool conj (entry "demo.core/new"))
    (read-model/note-write! "s")
    (reset! gate (promise))
    (let [t0     (System/nanoTime)
          answer (binding [read-model/*stale-wait-ms* 50] (search store params))
          ms     (/ (- (System/nanoTime) t0) 1e6)]
      (testing "the previous catalog answers, marked stale, while the rebuild is held"
        (is (= ["demo.core/old"] (:qns answer)))
        (is (true? (get-in answer [:meta :catalog-stale?])))
        (is (nat-int? (get-in answer [:meta :catalog-age-ms])))
        (is (< ms 5000) "the read did not wait for the held rebuild"))
      (testing "a second read joins the running rebuild without starting another"
        (let [before @scrolls]
          (is (true? (get-in (search store params) [:meta :catalog-stale?])))
          (is (= before @scrolls)))))
    (deliver @gate true)
    (reset! gate nil)
    (testing "once the rebuild lands, reads answer from the new catalog, unmarked"
      (let [fresh (loop [n 0]
                    (let [a (search store params)]
                      (if (or (not (get-in a [:meta :catalog-stale?])) (> n 200))
                        a
                        (do (Thread/sleep 10) (recur (inc n))))))]
        (is (= ["demo.core/new" "demo.core/old"] (:qns fresh)))
        (is (not (contains? (:meta fresh) :catalog-stale?)))))))

(deftest a-read-on-a-valid-catalog-is-not-marked
  (let [store (gated-store (atom [(entry "demo.core/old")]) (atom nil) (atom 0))]
    (search store params)
    (is (not (contains? (:meta (search store params)) :catalog-stale?)))))
