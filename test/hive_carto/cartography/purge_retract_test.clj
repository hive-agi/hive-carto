(ns hive-carto.cartography.purge-retract-test
  "RAM-9: what `purge/retract-carto-edges!` removes, and what it costs.

   Correctness: every cartography edge of the scope goes; edges of other
   scopes, and edges of this scope not created by cartography, stay; the
   return shape {:applied :retracted :tx-chunks} holds and chunks stay at
   1000.

   Cost: retracting 1000 edges must allocate under a fixed bound on the
   calling thread. Measured with dev/ram9_retract_probe.clj on Datalevin
   1.2.7 and the live :carto schema: 33 MB per 1000-edge chunk at 200k AND at
   1M edges (flat in store size), 56 MB for explicit [:db/retract e a v]
   datoms. The bound is 192 MB, about 6x the measured cost, and two orders of
   magnitude under the 23 GB a single live purge worker allocated: a
   transaction that reads the whole store, or a caller that materialises it,
   turns this red.

   Both tests run on a throwaway Datalevin store under target/ when Datalevin
   is on the classpath. The allocation pin needs it: the in-memory datahike
   store writes on its own thread, so the calling thread would allocate
   nothing and the pin would pass vacuously. Without Datalevin, correctness
   runs on the in-memory store and the pin is skipped with a warning."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.purge :as purge]
            [hive-carto.cartography.test-support.mem-slot :as mem]
            [hive-carto.runtime.ports :as ports])
  (:import [java.lang.management ManagementFactory]))

(def ^:private dtlv-schema
  "The live :carto schema for the edge attributes, as hive-datalevin
   translates hive-mcp's kg-schema (file/line/col are schemaless there too)."
  {:kg-edge/id            {:db/unique :db.unique/identity :db/valueType :db.type/string}
   :kg-edge/from          {:db/valueType :db.type/string}
   :kg-edge/to            {:db/valueType :db.type/string}
   :kg-edge/relation      {:db/valueType :db.type/keyword}
   :kg-edge/scope         {:db/valueType :db.type/string}
   :kg-edge/confidence    {:db/valueType :db.type/double}
   :kg-edge/created-by    {:db/valueType :db.type/string}
   :kg-edge/source-type   {:db/valueType :db.type/keyword}
   :kg-edge/last-verified {:db/index true :db/valueType :db.type/instant}})

(defn- dtlv-fn [sym] (try (requiring-resolve sym) (catch Throwable _ nil)))

(defn- dtlv-store
  "A store map {:q :tx! :close!} over a fresh Datalevin dir, or nil."
  []
  (when-let [get-conn (dtlv-fn 'datalevin.core/get-conn)]
    (let [q*    (dtlv-fn 'datalevin.core/q)
          db*   (dtlv-fn 'datalevin.core/db)
          tx*   (dtlv-fn 'datalevin.core/transact!)
          close (dtlv-fn 'datalevin.core/close)
          dir   (io/file "target" (str "ram9-purge-test-" (random-uuid)))
          conn  (get-conn (str dir) dtlv-schema {:background-sampling? false})]
      {:kind   :datalevin
       :q      (fn [query & inputs] (apply q* query (db* conn) inputs))
       :tx!    (fn [tx] (tx* conn (vec tx)) nil)
       :close! (fn [] (close conn)
                 (doseq [f (reverse (file-seq dir))] (.delete ^java.io.File f)))})))

(defn- mem-store []
  (let [s (mem/create!)]
    {:kind   :mem
     :q      (fn [query & inputs] (apply mem/q s query inputs))
     :tx!    (fn [tx] (mem/transact! s tx) nil)
     :close! (fn [] (mem/destroy! s))}))

(def ^:dynamic *store* nil)

(defn- with-store [f]
  (let [store (or (dtlv-store) (mem-store))]
    (try
      (ports/with-ports {:kg/slot-query     (fn [_slot query & [inputs]]
                                              (apply (:q store) query inputs))
                         :kg/slot-transact! (fn [_slot tx] ((:tx! store) tx))}
        (binding [*store* store] (f)))
      (finally ((:close! store))))))

(use-fixtures :each with-store)

(defn- edge [scope created-by i]
  {:kg-edge/id          (str scope "|" created-by "|" i)
   :kg-edge/from        (str "from-" i)
   :kg-edge/to          (str "to-" i)
   :kg-edge/relation    :depends-on
   :kg-edge/scope       scope
   :kg-edge/confidence  0.9
   :kg-edge/source-type :automated
   :kg-edge/created-by  created-by
   :kg-edge/file        "src/a.clj"
   :kg-edge/line        i})

(defn- seed! [scope created-by n]
  (doseq [chunk (partition-all 2000 (range n))]
    ((:tx! *store*) (mapv #(edge scope created-by %) chunk))))

(defn- count-edges [scope created-by]
  (or (ffirst ((:q *store*) '[:find (count ?e) :in $ ?s ?c
                              :where [?e :kg-edge/scope ?s]
                                     [?e :kg-edge/created-by ?c]]
               scope created-by))
      0))

(defn- datoms-left
  "Every datom still carrying one of the given edge ids, through any attribute
   (a retraction must not leave orphan attributes behind)."
  [scope created-by n]
  (or (ffirst ((:q *store*) '[:find (count ?e) :in $ [?id ...]
                              :where [?e :kg-edge/id ?id] [?e ?a _]]
               (mapv #(str scope "|" created-by "|" %) (range n))))
      0))

(deftest retracts-exactly-the-scopes-cartography-edges
  (seed! "dead-wt" "cartography" 2500)
  (seed! "dead-wt" "agent:manual" 7)
  (seed! "live" "cartography" 300)
  (let [r (#'purge/retract-carto-edges! "dead-wt")]
    (testing "return shape and chunking"
      (is (= {:applied 1 :retracted 2500 :tx-chunks 3} r)))
    (testing "every cartography edge of the scope is gone, with all its datoms"
      (is (zero? (count-edges "dead-wt" "cartography")))
      (is (zero? (datoms-left "dead-wt" "cartography" 2500))))
    (testing "other scopes and non-cartography edges are untouched"
      (is (= 7 (count-edges "dead-wt" "agent:manual")))
      (is (pos? (datoms-left "dead-wt" "agent:manual" 7)))
      (is (= 300 (count-edges "live" "cartography")))))
  (testing "idempotent: a second run on the cleaned scope is a no-op"
    (is (= {:applied 1 :retracted 0 :tx-chunks 0}
           (#'purge/retract-carto-edges! "dead-wt")))))

(defn- thread-alloc []
  (.getThreadAllocatedBytes
   ^com.sun.management.ThreadMXBean (ManagementFactory/getThreadMXBean)
   (.getId (Thread/currentThread))))

(def ^:private alloc-bound-bytes
  "6x the measured Datalevin cost of one 1000-edge chunk (33 MB). See ns doc."
  (* 192 1024 1024))

(defn- retract-cost
  "Bytes the calling thread allocates retracting the 1000 edges of `scope`."
  [scope]
  (System/gc)
  (let [a0 (thread-alloc)
        r  (#'purge/retract-carto-edges! scope)]
    (is (= 1000 (:retracted r)))
    (- (thread-alloc) a0)))

(def ^:private growth-bound
  "Allowed growth of the per-chunk cost when the store grows 8x. Measured on
   Datalevin: 1.0 (33 MB at 200k and at 1M edges). A per-transaction read of
   the store grows with it, so it crosses 2 well before the store is 8x."
  2.0)

(deftest retracting-1000-edges-allocates-under-a-store-independent-bound
  (if-not (= :datalevin (:kind *store*))
    (println "WARN purge-retract-test: Datalevin not on the classpath; allocation pin skipped")
    (do
      (doseq [s ["warmup" "victim-small" "victim-large"]] (seed! s "cartography" 1000))
      (doseq [s (range 2)] (seed! (str "bystander-" s) "cartography" 1000))
      ;; warm the query and transact paths so the pin measures the retraction,
      ;; not first-use compilation
      (#'purge/retract-carto-edges! "warmup")
      (let [small (retract-cost "victim-small")
            _     (doseq [s (range 2 24)] (seed! (str "bystander-" s) "cartography" 1000))
            large (retract-cost "victim-large")]
        (testing "absolute bound per 1000-edge chunk"
          (is (< large alloc-bound-bytes)
              (str "retracting 1000 edges allocated " (quot large 1048576)
                   " MB on the calling thread; bound "
                   (quot alloc-bound-bytes 1048576) " MB")))
        (testing "the cost does not grow with the store (3k -> 25k edges)"
          (is (< large (* growth-bound (max small 1)))
              (str "1000-edge retract cost " (quot small 1048576) " MB at 3k edges and "
                   (quot large 1048576) " MB at 25k edges")))
        (is (= 1000 (count-edges "bystander-23" "cartography")))))))
