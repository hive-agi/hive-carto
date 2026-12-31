;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.vectordb-paging-test
  "Gate for perf-w2 step 5: no carto read asks the vector store for more than
   a page, and a count is the store's count, not a scroll.

   The stub store RECORDS every request it is sent and answers from a fixed
   row set. The page and count ports are optional and newer than some
   hive-spi builds, so they are extended onto the stub at load time when this
   hive-spi has them; `ported` says whether it did."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.catchup-status :as catchup]
            [hive-carto.cartography.delete-file :as delete-file]
            [hive-carto.cartography.purge :as purge]
            [hive-carto.cartography.store-breaker :as breaker]
            [hive-carto.cartography.vectordb-facade :as facade]
            [hive-carto.cartography.vectordb-paging :as paging]
            [hive-carto.cartography.worktree.archive :as archive]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]
            [hive-carto.cartography.path-anchor :as anchor]))

(def ^:private stub-anchor
  "No project root: a real one is resolved by reading the index, whose reads
   would be recorded here as if the caller had sent them."
  (reify anchor/IPathAnchor
    (-root [_ _] nil)
    (-exists? [_ _] false)))

(use-fixtures :each
  (fn [run]
    (binding [breaker/*slots* (atom {})
              anchor/*anchor* stub-anchor
              paging/*page-size* 3]
      (run))))

(defn- matches?
  [{:keys [tags project-id project-ids]} row]
  (and (every? (set (:tags row)) tags)
       (or (nil? project-id) (= project-id (:project-id row)))
       (or (empty? project-ids) (contains? (set project-ids) (:project-id row)))))

(defn- project
  [row fields]
  (if (seq fields) (select-keys row (cons :id (map keyword fields))) row))

(deftype RecordingStore [rows calls]
  memory/IMemoryStore
  (connect! [_ _] true)
  (disconnect! [_] true)
  (connected? [_] true)
  (health-check [_] {:ok true})
  (add-entry! [_ entry] (:id entry))
  (get-entry [_ id] (first (filter #(= id (:id %)) rows)))
  (update-entry! [_ _ _] nil)
  (delete-entry! [_ _] true)
  (query-entries [_ opts]
    (swap! calls conj [:query-entries opts])
    (vec (take (:limit opts 100) (filter #(matches? opts %) rows))))
  (search-similar [_ _ _] [])
  (supports-semantic-search? [_] false)
  (cleanup-expired! [_] {:count 0 :deleted-ids []})
  (entries-expiring-soon [_ _ _] [])
  (find-duplicate [_ _ _ _] nil)
  (store-status [_] {:status :ok :backend :stub})
  (reset-store! [_] nil))

(defn- page*
  [^RecordingStore s {:keys [limit cursor output-fields] :as opts}]
  (swap! (.-calls s) conj [:query-page opts])
  (let [hits  (filterv #(matches? opts %) (.-rows s))
        start (or cursor 0)
        end   (min (count hits) (+ start limit))]
    {:rows        (mapv #(project % output-fields) (subvec hits start end))
     :next-cursor (when (< end (count hits)) end)}))

(defn- count* [^RecordingStore s opts]
  (swap! (.-calls s) conj [:count-entries opts])
  (long (count (filter #(matches? opts %) (.-rows s)))))

(def ^:private ported
  (let [page-p  (some-> (ns-resolve 'hive-spi.memory.ports 'IMemoryStorePage) deref)
        count-p (some-> (ns-resolve 'hive-spi.memory.ports 'IMemoryStoreCount) deref)]
    (when page-p (extend RecordingStore page-p {:query-page page*}))
    (when count-p (extend RecordingStore count-p {:count-entries count*}))
    (boolean (and page-p count-p))))

(defn- fixture-rows [n]
  (vec (for [i (range n)]
         {:id (str "e" i) :project-id "demo" :type "snippet"
          :content (str "(defn f" i " [])")
          :tags ["carto" (str "qn:demo/f" i) "file:src/demo.clj"]})))

(defn- with-store [n f]
  (let [calls (atom [])
        store (->RecordingStore (fixture-rows n) calls)]
    ;; An empty KG slot: these tests are about the vector store.
    (ports/with-ports {:memory/store  (fn [_slot] store)
                       :kg/slot-query (fn [_slot _q _inputs] [])}
      (f calls))))

(defn- asked [calls]
  (map (fn [[_ opts]] (:limit opts)) (filter #(= :query-page (first %)) @calls)))

(deftest every-read-asks-for-at-most-a-page
  (when ported
    (testing "an :all read walks the cursor, a page per request, and returns every row"
      (with-store 10
        (fn [calls]
          (let [rows (facade/query-entries :tags ["carto"] :project-id "demo"
                                           :limit :all :output-fields ["id"])]
            (is (= 10 (count rows)))
            (is (= (set (map #(str "e" %) (range 10))) (set (map :id rows))))
            (is (every? #(<= % 3) (asked calls)))
            (is (= 4 (count (asked calls))))
            (is (not-any? #(= :query-entries (first %)) @calls)
                "no single unbounded query-entries is sent")
            (is (every? #(= ["id"] (:output-fields (second %))) @calls)
                "the projection reaches the store")))))
    (testing "a bounded read stops at its limit"
      (with-store 10
        (fn [calls]
          (is (= 5 (count (facade/query-entries :tags ["carto"] :project-id "demo" :limit 5))))
          (is (= [3 2] (asked calls))))))))

(deftest the-worst-callers-page
  (when ported
    (doseq [[label thunk]
            [[:archive     #(archive/collect-scope! "demo")]
             [:purge       #(purge/purge-scope! "demo")]
             [:delete-file #(delete-file/delete-file!
                             {:file "/nowhere/src/demo.clj" :scope "demo"}
                             {:git-repo? (constantly false) :git-tracked? (constantly false)})]]]
      (with-store 7
        (fn [calls]
          (thunk)
          (is (seq (asked calls)) (str label " read through pages"))
          (is (every? #(<= % 3) (asked calls)) (str label " never asked for more than a page"))
          (is (not-any? #(= :query-entries (first %)) @calls)
              (str label " sent no scroll-everything query")))))))

(deftest purge-reads-ids-only
  (when ported
    (with-store 7
      (fn [calls]
        (is (= {:carto-entries 7 :kg-edges 0}
               (:would-purge (purge/purge-scope! "demo"))))
        (is (every? #(= ["id"] (:output-fields (second %))) @calls))))))

(deftest counts-use-the-store-count
  (when ported
    (with-store 12
      (fn [calls]
        (is (= 12 (facade/count-entries :tags ["carto"] :project-id "demo")))
        (is (= [:count-entries] (map first @calls)) "one count, no rows read")))
    (testing "catchup status counts with count-entries"
      ;; No cached count may short-circuit the live one: a fresh cache from
      ;; an earlier test answers {:count nil} without counting.
      (binding [catchup/*count-ttl-ms*     0
                catchup/*count-cache-path* nil]
        (with-store 12
          (fn [calls]
            (is (= 12 (:count (#'catchup/indexed-forms-count "demo"))))
            (is (some #(= :count-entries (first %)) @calls))
            (is (every? (fn [[op opts]]
                          (or (= :count-entries op)
                              ;; the one-row populated probe
                              (and (= :query-page op) (= 1 (:limit opts)))))
                        @calls)
                "a count plus at most one-row probes, never a row scroll")))))))

(deftest a-store-without-the-ports-is-read-per-variant
  (let [calls (atom [])
        store (reify memory/IMemoryStore
                (query-entries [_ opts] (swap! calls conj opts) [{:id "x" :tags ["carto"]}])
                (store-status [_] {:status :ok}))]
    (ports/with-ports {:memory/store (fn [_slot] store)}
      (is (= 1 (count (facade/query-entries :tags ["carto"] :limit :all))))
      (is (= Integer/MAX_VALUE (:limit (first @calls))))
      (is (= 1 (facade/count-entries :tags ["carto"]))))))
