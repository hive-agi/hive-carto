;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.neighbors-roundtrip-test
  "Card [CARTO-PERF] carto_callers/callees: resolving the neighbors of a qn
   costs a CONSTANT number of store round trips, not one per neighbor.

   The snippet batch answers for every neighbor id; an id it did not return is
   a dangling edge target (an external var) and must not cost a per-id store
   read that can only repeat the miss."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.carto.read.edge-helpers :as edges]
            [hive-carto.artisan.carto.read.neighbors :as nb]
            [hive-carto.artisan.carto.read.resolve :as resolve]))

(defn- dep-edge [from conf]
  {:kg-edge/from from :kg-edge/relation :depends-on :kg-edge/confidence conf})

(defn- entry [id]
  {:id id :tags ["carto" (str "qn:demo.core/" id) "ns:demo.core"]})

(defmacro ^:private counting
  "Run body with the store seams stubbed and counting. `present` is the set of
   ids the store holds a snippet for. Binds `batch-calls`, `single-calls` and
   `locations` (atoms)."
  [present batch-calls single-calls & body]
  `(with-redefs-fn
     {#'resolve/get-entries      (fn [ids#] (swap! ~batch-calls conj (vec ids#))
                                   (mapv entry (filter ~present ids#)))
      #'resolve/get-entry        (fn [id#] (swap! ~single-calls conj id#)
                                   (when (~present id#) (entry id#)))
      #'resolve/snippet->location (fn [_# _#] {:file "/x.clj" :line 1 :col 1})}
     (fn [] ~@body)))

(def ^:private edge-reader
  "Edge reads only: the snippet prefetch and per-id fallback stay LIVE so the
   store seams above see every round trip."
  {:edges-to (fn [ids _]
               {(first ids) (mapv #(dep-edge (str "n" %) 0.9) (range 30))})})

(deftest neighbors-cost-one-batch-read-however-many
  (let [batch  (atom [])
        single (atom [])
        ;; 30 neighbors; every third one is dangling (no snippet in the store)
        present (set (map #(str "n" %) (remove #(zero? (mod % 3)) (range 30))))]
    (counting present batch single
      (let [rows (nb/neighbor-rows :in {:qn "demo.core/target" :scope "s"}
                                   (fn [_ _] {:entry-ids ["target"]})
                                   edge-reader)]
        (is (= 30 (count rows)) "every edge still yields a row")
        (is (= 1 (count @batch)) "ONE snippet batch for all 30 neighbors")
        (is (= 30 (count (first @batch))))
        (is (= [] @single) "a dangling neighbor costs no per-id store read")
        (is (= 10 (count (filter :missing-entry? rows)))
            "dangling neighbors stay visible as unresolved rows")))))

(deftest an-unavailable-batch-still-falls-back-per-id
  (let [single (atom [])]
    (with-redefs-fn
      {#'resolve/get-entries (fn [_] nil)
       #'resolve/get-entry   (fn [id] (swap! single conj id) (entry id))
       #'resolve/snippet->location (fn [_ _] {:file "/x.clj" :line 1 :col 1})}
      (fn []
        (let [rows (nb/neighbor-rows :in {:qn "demo.core/target" :scope "s"}
                                     (fn [_ _] {:entry-ids ["target"]})
                                     edge-reader)]
          (is (= 30 (count rows)))
          (is (= 30 (count @single)) "no batch answer: every id is read per id"))))))

(deftest neighbor-rows-of-ids-costs-one-batch-read
  (let [batch  (atom [])
        single (atom [])
        present (set (map #(str "n" %) (range 0 30 2)))]
    (counting present batch single
      (with-redefs [edges/batch-get-edges-to
                    (fn [ids _] {(first ids) (mapv #(dep-edge (str "n" %) 0.9) (range 30))})]
        (let [rows (nb/neighbor-rows-of-ids :in ["target"] {:scope "s"})]
          (is (= 30 (count rows)))
          (is (= 1 (count @batch)))
          (is (= [] @single)))))))

(deftest prefetch-entries-vouches-only-for-a-batch-that-answered
  (testing "an answered batch is authoritative, even when it returned nothing"
    (with-redefs-fn {#'resolve/get-entries (fn [_] [])}
      #(is (:carto/authoritative? (meta (edges/prefetch-entries ["a"]))))))
  (testing "an unavailable batch is not"
    (with-redefs-fn {#'resolve/get-entries (fn [_] nil)}
      #(is (not (:carto/authoritative? (meta (edges/prefetch-entries ["a"])))))))
  (testing "no ids, no round trip"
    (let [calls (atom 0)]
      (with-redefs-fn {#'resolve/get-entries (fn [_] (swap! calls inc) [])}
        #(edges/prefetch-entries [nil]))
      (is (zero? @calls)))))

(def ^:private gen-prefetched
  (gen/let [ids (gen/set (gen/elements ["a" "b" "c"]))
            vouched? gen/boolean]
    (with-meta (into {} (map (fn [i] [i {:id i}])) ids)
               (when vouched? {:carto/authoritative? true}))))

(defspec prefetch-status-agrees-with-the-map 200
  (prop/for-all [p gen-prefetched
                 nid (gen/elements ["a" "b" "c"])]
    (= (edges/prefetch-status p nid)
       (cond (contains? p nid) :hit
             (:carto/authoritative? (meta p)) :absent
             :else :unknown))))

(deftrifecta prefetch-status
  hive-carto.artisan.carto.read.edge-helpers/prefetch-status
  {:golden-path "test/golden/carto/edge-helpers-prefetch-status.edn"
   :apply?      true
   :cases
   {:hit            [{"a" {:id "a"}} "a"]
    :absent         [(with-meta {} {:carto/authoritative? true}) "a"]
    :unknown        [{} "a"]
    :hit-vouched    [(with-meta {"a" {:id "a"}} {:carto/authoritative? true}) "a"]}
   :gen       (gen/let [p gen-prefetched
                        nid (gen/elements ["a" "b" "c"])]
                [p nid])
   :pred      (fn [r] (contains? #{:hit :absent :unknown} r))
   :num-tests 100
   :mutations
   [["always-unknown" (fn [_ _] :unknown)]
    ["always-absent"  (fn [_ _] :absent)]
    ["ignore-vouch"   (fn [p nid] (if (contains? p nid) :hit :unknown))]]})
