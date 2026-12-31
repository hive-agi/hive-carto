;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.path-migrate-test
  "The relativize migration copies before it rewrites and never deletes
. Every effect is a stub."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.path-migrate :as pm]))

(def ^:private root "/w/b/proj")

(def ^:private rows
  [{:id "1" :tags ["carto" "file:/w/b/proj/src/a.clj"]}
   {:id "2" :tags ["carto" "file:src/already.clj"]}
   {:id "3" :tags ["carto" "file:/w/a/proj/src/c.clj"]}
   {:id "4" :tags ["carto" "file:/w/a/proj/src/gone.clj"]}
   {:id "5" :tags ["carto" "ns:x"]}])

(defn- deps [log & {:keys [backup-ok?] :or {backup-ok? true}}]
  {:root          root
   :exists?       #{"/w/b/proj/src/c.clj"}
   :query         (fn [_] rows)
   :write-backup! (fn [_ rs] (swap! log conj [:backup (mapv :id rs)])
                    (when backup-ok? {:file "stub"}))
   :update-tags!  (fn [id tags] (swap! log conj [:update id tags]) true)})

(deftest dry-run-writes-nothing
  (let [log (atom [])
        r   (pm/migrate! (deps log) "proj" {})]
    (is (true? (:dry-run? r)))
    (is (= 2 (:planned r)) "row 1 (under root) and row 3 (re-anchored)")
    (is (= 1 (:unanchored r)) "row 4 names no file here and is left alone")
    (is (empty? @log))))

(deftest apply-backs-up-first-then-updates-in-place
  (let [log (atom [])
        r   (pm/migrate! (deps log) "proj" {:apply? true})]
    (is (= [:backup ["1" "3"]] (first @log)) "backup precedes any update")
    (is (= #{[:update "1" ["carto" "file:src/a.clj"]]
             [:update "3" ["carto" "file:src/c.clj"]]}
           (set (rest @log))))
    (is (= 2 (:updated r)))
    (is (not-any? #(= "4" (second %)) @log) "unanchored row untouched, not deleted")))

(deftest failed-backup-aborts
  (let [log (atom [])
        r   (pm/migrate! (deps log :backup-ok? false) "proj" {:apply? true})]
    (is (:error r))
    (is (not-any? #(= :update (first %)) @log))))

(deftest no-root-refuses
  (is (:error (pm/migrate! (assoc (deps (atom [])) :root nil) "proj" {}))))
