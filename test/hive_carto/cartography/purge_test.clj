(ns hive-carto.cartography.purge-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.purge :as purge]
            [hive-carto.cartography.vectordb-facade :as vectordb]))

(def entries
  [{:id "a" :tags ["carto"]}
   {:id "b" :tags ["carto"]}])

(deftest purge-deletes-through-the-registered-store
  (let [deleted (atom nil)]
    (with-redefs [vectordb/query-entries (fn [& _] entries)
                  vectordb/delete-entries! (fn [ids]
                                             (reset! deleted (vec ids))
                                             {:requested 2 :deleted 2
                                              :deleted-ids (vec ids) :failed []})]
      (with-redefs-fn {#'purge/count-carto-edges (constantly 3)
                       #'purge/retract-carto-edges! (constantly {:applied 1 :retracted 3})}
        (fn []
          (let [result (purge/purge-scope! "demo" :i-mean-it true)]
            (is (= ["a" "b"] @deleted))
            (is (= 2 (get-in result [:store :deleted])))
            (is (= {:carto-entries 2 :kg-edges 3} (:before result)))
            (is (not (contains? result :qdrant)))))))))

(deftest purge-dry-run-does-not-delete
  (let [deleted? (atom false)]
    (with-redefs [vectordb/query-entries (fn [& _] entries)
                  vectordb/delete-entries! (fn [_]
                                             (reset! deleted? true))]
      (with-redefs-fn {#'purge/count-carto-edges (constantly 3)}
        (fn []
          (let [result (purge/purge-scope! "demo")]
            (is (:dry-run? result))
            (is (= {:carto-entries 2 :kg-edges 3} (:would-purge result)))
            (is (false? @deleted?))))))))
