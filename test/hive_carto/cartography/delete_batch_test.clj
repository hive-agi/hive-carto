(ns hive-carto.cartography.delete-batch-test
  "The scan, reap and reconcile sweeps hand their ids to the store in ONE
   delete call when the store map carries :delete-many!, and fall back to one
   :delete! per id when it does not. Stores are plain injected maps; nothing
   is redefined."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.delete-batch :as db]
            [hive-carto.cartography.scan.hashes :as hashes]
            [hive-carto.cartography.scan.tags :as tags]
            [hive-carto.cartography.reconcile.entries :as entries]))

(defn- counting-store
  "An in-memory row store whose deletes are logged per call:
   [:one id] for :delete!, [:many ids] for :delete-many!."
  [rows batch?]
  (let [rows  (atom rows)
        calls (atom [])
        drop! (fn [id] (swap! rows dissoc id))]
    (cond-> {:rows  rows
             :calls calls
             :query (fn [ts] (filterv (fn [e] (every? (set (:tags e)) ts)) (vals @rows)))
             :add!  (fn [e] (swap! rows assoc (:id e) e) (:id e))
             :delete! (fn [id] (swap! calls conj [:one id]) (drop! id))}
      batch? (assoc :delete-many!
                    (fn [ids] (swap! calls conj [:many (vec ids)])
                      (run! drop! ids)
                      {:deleted-ids (vec ids) :failed []})))))

(deftest delete-all-one-call-when-batched
  (let [{:keys [calls] :as s} (counting-store {} true)
        r (db/delete-all! s ["a" "b" nil "a" "c"])]
    (is (= [[:many ["a" "b" "c"]]] @calls) "one call, nils and dupes dropped")
    (is (= ["a" "b" "c"] (:deleted-ids r)))
    (is (= [] (:failed r)))))

(deftest delete-all-per-id-without-batch
  (let [{:keys [calls] :as s} (counting-store {} false)]
    (db/delete-all! s ["a" "b"])
    (is (= [[:one "a"] [:one "b"]] @calls))))

(deftest delete-all-records-failures
  (testing "per id: a throw fails that id only"
    (let [r (db/delete-all! {:delete! #(when (= % "b") (throw (ex-info "boom" {})))}
                            ["a" "b" "c"])]
      (is (= ["a" "c"] (:deleted-ids r)))
      (is (= ["b"] (map :id (:failed r))))))
  (testing "batch: a throw fails every id"
    (let [r (db/delete-all! {:delete-many! (fn [_] (throw (ex-info "down" {})))} ["a" "b"])]
      (is (= [] (:deleted-ids r)))
      (is (= ["a" "b"] (map :id (:failed r))))))
  (testing "no ids: no call"
    (let [called (atom 0)]
      (db/delete-all! {:delete-many! (fn [_] (swap! called inc))} [])
      (is (zero? @called)))))

(defn- hash-row [id fp sha]
  {:id id :tags [tags/carto-tag tags/perfile-hash-tag (tags/file-path-tag fp) (tags/sha-tag sha)]})

(deftest store-hashes-issues-one-delete-per-pass
  (let [rows  {"r1" (hash-row "r1" "/p/a.clj" "old")
               "r2" (hash-row "r2" "/p/b.clj" "old")
               "r3" (hash-row "r3" "/p/gone.clj" "x")
               "r4" (hash-row "r4" "/p/kept.clj" "same")}
        {:keys [calls] :as s} (counting-store rows true)
        s     (assoc s :exists? #(not= % "/p/gone.clj"))
        out   (hashes/store-hashes!* s {"/p/a.clj" "new" "/p/b.clj" "new" "/p/c.clj" "n"}
                                     "proj" {:migrate-legacy? false})]
    (is (= 1 (count @calls)) "updated + removed rows share ONE delete call")
    (is (= #{"r1" "r2" "r3"} (set (second (first @calls)))))
    (is (= {:added 1 :updated 2 :deleted 1 :preserved 1}
           (select-keys out [:added :updated :deleted :preserved])))
    (is (= #{"/p/gone.clj"} (:deleted-paths out)))
    (testing "the updated rows are re-added after the delete"
      (is (= #{"/p/a.clj" "/p/b.clj" "/p/c.clj" "/p/kept.clj"}
             (set (map tags/entry-file-path (vals @(:rows s)))))))))

(deftest store-hashes-throws-before-adding-when-a-delete-fails
  (let [added (atom [])
        s     {:query        (fn [_] [(hash-row "r1" "/p/a.clj" "old")])
               :add!         (fn [e] (swap! added conj e))
               :delete!      (fn [_] nil)
               :delete-many! (fn [ids] {:deleted-ids [] :failed (mapv (fn [i] {:id i}) ids)})}]
    (is (thrown? clojure.lang.ExceptionInfo
                 (hashes/store-hashes!* s {"/p/a.clj" "new"} "proj" {:migrate-legacy? false})))
    (is (empty? @added))))

(deftest store-hashes-per-id-fallback-unchanged
  (let [{:keys [calls] :as s} (counting-store {"r1" (hash-row "r1" "/p/a.clj" "old")} false)]
    (hashes/store-hashes!* s {"/p/a.clj" "new"} "proj" {:migrate-legacy? false})
    (is (= [[:one "r1"]] @calls))))

(deftest retract-stale-by-ns-one-call-per-ns
  (let [calls   (atom [])
        rows    [{:id "s1" :tags ["carto" "ns:a" "qn:a/x" "file:/a.clj"]}
                 {:id "s2" :tags ["carto" "ns:a" "qn:a/y" "file:/a.clj"]}
                 {:id "s3" :tags ["carto" "ns:a" "qn:a/keep" "file:/a.clj"]}]
        bridges {:query-by-tags (fn [_ _] rows)
                 :delete!       (fn [id] (swap! calls conj [:one id]))
                 :delete-many!  (fn [ids] (swap! calls conj [:many (vec ids)])
                                  {:deleted-ids (vec ids) :failed []})
                 :file->ns      (constantly "a")}
        out     (entries/retract-stale-by-ns! "p" {"a" #{"a/keep"}} bridges)]
    (is (= [[:many ["s1" "s2"]]] @calls))
    (is (= 2 (:retracted out)))
    (is (= ["s1" "s2"] (:retracted-ids out)))))

(deftest retract-stale-by-ns-partial-failure
  (let [bridges {:query-by-tags (fn [_ _] [{:id "s1" :tags ["qn:a/x"]} {:id "s2" :tags ["qn:a/y"]}])
                 :delete!       (fn [_] nil)
                 :delete-many!  (fn [_] {:deleted-ids ["s1"] :failed [{:id "s2"}]})}
        out     (entries/retract-stale-by-ns! "p" {"a" #{}} bridges)]
    (is (= 1 (:retracted out)))
    (is (= ["s1"] (:retracted-ids out)))
    (is (= :snippet-delete-failed (:reason out)))))

(deftest retract-files-hash-rows-one-call
  (let [calls (atom [])
        rows  [(hash-row "h1" "/p/a.clj" "s") (hash-row "h2" "/p/b.clj" "s")
               (hash-row "h3" "/p/other.clj" "s")]
        store {:query        (fn [[_ tier]] (if (= tier tags/perfile-hash-tag) rows []))
               :delete!      (fn [id] (swap! calls conj [:one id]))
               :delete-many! (fn [ids] (swap! calls conj [:many (vec ids)])
                               {:deleted-ids (vec ids) :failed []})}
        out   ((requiring-resolve 'hive-carto.cartography.scan.universe/retract-files!)
               "proj-delete-batch-test" ["/p/a.clj" "/p/b.clj"]
               {:sweep-fn (fn [_ _] {:retracted 0 :retracted-ids []})
                :edges-fn (fn [_ _] {:retracted 0})
                :store    store})]
    (is (= [[:many ["h1" "h2"]]] @calls))
    (is (= 2 (:hash-rows out)))))
