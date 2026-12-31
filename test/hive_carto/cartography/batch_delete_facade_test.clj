(ns hive-carto.cartography.batch-delete-facade-test
  "vectordb-facade/delete-entries! takes the store's batch delete
   (hive-spi IMemoryStoreBatchDelete) when the store has it, one round trip
   per chunk, and keeps the per-id path for a store without it. Real stores
   (the hive-spi stub, and a store answering only IMemoryStore), no redefs.
   The port is resolved by name: against a hive-spi without it the batch
   cases pass vacuously and the per-id path is still checked."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.vectordb-facade :as vectordb]
            [hive-carto.cartography.vectordb-paging :as paging]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.memory.ports :as memory]
            [hive-spi.memory.stub :as stub]))

(use-fixtures :each
  (fn [f] (ports/clear!) (try (f) (finally (ports/clear!)))))

(def ^:private port (some-> (ns-resolve 'hive-spi.memory.ports 'IMemoryStoreBatchDelete) deref))

(defn- counting-store
  "The stub, counting single and batch deletes into CALLS. Implements the
   batch delete port only when BATCH? (and this hive-spi has it)."
  [calls batch?]
  (let [s    (stub/create-store)
        base (reify memory/IMemoryStore
               (get-entry [_ id] (memory/get-entry s id))
               (add-entry! [_ e] (memory/add-entry! s e))
               (delete-entry! [_ id]
                 (swap! calls update :single (fnil inc 0))
                 (memory/delete-entry! s id)))]
    (if (and batch? port)
      (let [store (reify memory/IMemoryStore
                    (get-entry [_ id] (memory/get-entry base id))
                    (add-entry! [_ e] (memory/add-entry! base e))
                    (delete-entry! [_ id] (memory/delete-entry! base id)))]
        (extend (class store) port
                {:delete-entries! (fn [_ ids]
                                    (swap! calls update :batch (fnil inc 0))
                                    ((ns-resolve 'hive-spi.memory.ports 'delete-entries!) s ids))})
        store)
      base)))

(defn- seed! [store n]
  (mapv (fn [i] (memory/add-entry! store {:id (str "id-" i) :type "snippet" :content (str "c" i)}))
        (range n)))

(defn- install! [store]
  (ports/install! {:memory/store (fn [_slot] store)}))

(deftest batch-port-store-is-one-round-trip-per-chunk
  (when port
    (let [calls (atom {})
          store (counting-store calls true)
          ids   (seed! store 1200)]
      (install! store)
      (is (some? (paging/batch-delete-fn store)))
      (let [r (vectordb/delete-entries! (concat ids ["id-0" "missing"]))]
        (is (= 1201 (:requested r)) "distinct ids")
        (is (= 1201 (:deleted r)))
        (is (= (vec (concat ids ["missing"])) (:deleted-ids r)) "outcomes keep the order of ids")
        (is (= [] (:failed r))))
      (is (= {:batch 3} @calls) "1201 ids at 500 a chunk: three batch deletes, no single one")
      (is (every? nil? (map #(memory/get-entry store %) ids))))))

(deftest store-without-the-port-keeps-the-per-id-path
  (let [calls (atom {})
        store (counting-store calls false)
        ids   (seed! store 30)]
    (install! store)
    (is (nil? (paging/batch-delete-fn store)))
    (let [r (vectordb/delete-entries! ids)]
      (is (= 30 (:deleted r)))
      (is (= ids (:deleted-ids r))))
    (is (= {:single 30} @calls))))

(deftest batch-results-are-read-as-single-delete-results
  (when port
    (let [store (reify memory/IMemoryStore
                  (delete-entry! [_ _] true))]
      (extend (class store) port
              {:delete-entries! (fn [_ ids]
                                  (mapv #(if (= "bad" %) {:success? false :error :refused} true) ids))})
      (install! store)
      (testing "a failure result lands in :failed, the others are deleted"
        (is (= {:requested 3 :deleted 2 :deleted-ids ["a" "b"]
                :failed [{:id "bad" :result {:success? false :error :refused}}]}
               (vectordb/delete-entries! ["a" "bad" "b"])))))))

(deftest a-throwing-batch-falls-back-to-per-id-deletes
  (when port
    (let [singles (atom 0)
          store   (reify memory/IMemoryStore
                    (delete-entry! [_ _] (swap! singles inc) true))]
      (extend (class store) port
              {:delete-entries! (fn [_ _] (throw (ex-info "UNAVAILABLE" {})))})
      (install! store)
      (is (= 2 (:deleted (vectordb/delete-entries! ["a" "b"]))))
      (is (= 2 @singles)))))
