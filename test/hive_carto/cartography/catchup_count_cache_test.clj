(ns hive-carto.cartography.catchup-count-cache-test
  "Regression for an earlier bug report: catchup's carto-status
   reported indexed-forms nil / 'did not answer :count-entries within
   15000ms' and the :carto breaker open.

   Root cause: hive-cloak's VisibilityLayer walks and judges every row of a
   count its scope cannot split exactly (93k rows, 16.2 s, measured
   2026-11-09) while the store's own count answers in ~35 ms. The walk missed
   the 15 s read deadline and opened the :carto breaker for every reader.

   Pinned here: catchup never waits past *count-wait-ms* for the count, the
   count runs under the wide *count-deadline-ms* (not the 15 s read deadline),
   a slow or failed live count is answered with the cached last known count
   and its age, a one-row probe decides populated vs empty, and the cache
   persists across a JVM (file) and refreshes only past its TTL."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.java.io :as io]
            [hive-carto.cartography.catchup-status :as cs]
            [hive-carto.cartography.vectordb-deadline :as dl]))

(defn- reset-cache! []
  (reset! @#'cs/count-cache nil)
  (reset! @#'cs/in-flight {}))

(use-fixtures :each (fn [t] (reset-cache!) (t) (reset-cache!)))

(defn- tmp-path []
  (let [f (java.io.File/createTempFile "carto-count-cache" ".edn")]
    (.delete f)
    (.deleteOnExit f)
    (.getPath f)))

(defn- with-store
  "Run `f` with the facade's count/query resolved to the given fns."
  [{:keys [count-fn query-fn]} f]
  (with-redefs [cs/try-resolve (fn [sym]
                                 (case sym
                                   hive-carto.cartography.vectordb-facade/count-entries count-fn
                                   hive-carto.cartography.vectordb-facade/query-entries query-fn
                                   hive-carto.cartography.vectordb-deadline/*read-deadline-ms* #'dl/*read-deadline-ms*
                                   nil))]
    (f)))

(def ^:private one-row (fn [& _] [{:id "x"}]))

(defn- await-cache [pid n]
  (loop [i 0]
    (let [c (:count (#'cs/cached-count pid))]
      (if (or (= n c) (> i 100)) c (do (Thread/sleep 20) (recur (inc i)))))))

(deftest live-count-answers-in-time
  (binding [cs/*count-cache-path* (tmp-path) cs/*count-wait-ms* 2000]
    (with-store {:count-fn (fn [& _] 42) :query-fn one-row}
      #(let [r (#'cs/indexed-forms-count "p")]
         (is (= 42 (:count r)))
         (is (true? (:populated? r)))
         (is (= 42 (:count (#'cs/cached-count "p"))) "a live answer is remembered")))))

(deftest slow-count-answers-from-cache-with-age
  (let [path (tmp-path)
        gate (promise)]
    (binding [cs/*count-cache-path* path cs/*count-wait-ms* 50 cs/*count-ttl-ms* 0
              cs/*now-ms* (constantly 10000)]
      (spit path (pr-str {"p" {:count 900 :at 4000}}))
      (with-store {:count-fn (fn [& _] @gate 950) :query-fn one-row}
        #(let [r (#'cs/indexed-forms-count "p")]
           (is (nil? (:count r)) "the live count did not answer within the wait")
           (is (true? (:pending? r)))
           (is (= {:count 900 :at 4000 :age-ms 6000} (:cached r))
               "the persisted last known count is reported with its age")
           (deliver gate true)
           (is (= 950 (await-cache "p" 950))
               "the background count still lands in the cache"))))))

(deftest background-count-gets-the-wide-deadline
  (let [seen (promise)]
    (binding [cs/*count-cache-path* (tmp-path) cs/*count-deadline-ms* 123456]
      (with-store {:count-fn (fn [& _] (deliver seen dl/*read-deadline-ms*) 1) :query-fn one-row}
        #(do (#'cs/indexed-forms-count "p")
             (is (= 123456 (deref seen 2000 nil))
                 "the count must not run under the 15 s read deadline that trips the breaker"))))))

(deftest single-flight
  (let [calls (atom 0) gate (promise)]
    (binding [cs/*count-cache-path* (tmp-path) cs/*count-wait-ms* 20]
      (with-store {:count-fn (fn [& _] (swap! calls inc) @gate 7) :query-fn one-row}
        #(do (#'cs/indexed-forms-count "p")
             (#'cs/indexed-forms-count "p")
             (is (= 1 @calls) "a second catchup joins the running count")
             (deliver gate true)
             (is (= 7 (await-cache "p" 7))))))))

(deftest fresh-cache-skips-the-count
  (let [calls (atom 0)]
    (binding [cs/*count-cache-path* (tmp-path) cs/*count-ttl-ms* 60000
              cs/*now-ms* (constantly 1000)]
      (#'cs/remember-count! "p" 5)
      (with-store {:count-fn (fn [& _] (swap! calls inc) 6) :query-fn one-row}
        #(let [r (#'cs/indexed-forms-count "p")]
           (is (zero? @calls))
           (is (= 5 (get-in r [:cached :count]))))))))

(deftest probe-decides-empty-and-unanswered
  (binding [cs/*count-cache-path* (tmp-path)]
    (testing "no row -> empty, count 0, no count query sent"
      (with-store {:count-fn (fn [& _] (throw (ex-info "must not count" {})))
                   :query-fn (fn [& _] [])}
        #(is (= {:count 0 :populated? false} (#'cs/indexed-forms-count "p")))))
    (testing "store not answering -> error, cached count kept"
      (#'cs/remember-count! "p" 77)
      (with-store {:count-fn (fn [& _] 1)
                   :query-fn (fn [& _] (throw (ex-info "breaker open" {})))}
        #(let [r (#'cs/indexed-forms-count "p")]
           (is (nil? (:count r)))
           (is (= "breaker open" (:error r)))
           (is (= 77 (get-in r [:cached :count]))))))))

(deftest cache-persists-to-file
  (let [path (tmp-path)]
    (binding [cs/*count-cache-path* path]
      (#'cs/remember-count! "p" 3)
      (reset-cache!)
      (is (= 3 (:count (#'cs/cached-count "p"))) "a fresh JVM reads the last count")
      (is (.exists (io/file path))))))

(deftest readiness-uses-probe-and-cache
  (testing "a pending count on a populated store is :ready, never :empty"
    (let [r (#'cs/derive-readiness {:lsp-up? true :carto-store? true :indexed-forms nil
                                    :indexed-forms-populated? true
                                    :indexed-forms-cached 900 :cached-age-ms 6000
                                    :scan-status "done"})]
      (is (= :ready (:readiness r)))
      (is (re-find #"900 forms, 6s ago" (:hint r)))))
  (testing "query-error carries the cached count"
    (let [r (#'cs/derive-readiness {:lsp-up? true :carto-store? true :indexed-forms nil
                                    :indexed-forms-error "did not answer"
                                    :indexed-forms-cached 900 :cached-age-ms 6000})]
      (is (= :query-error (:readiness r)))
      (is (some #(re-find #"Last known count: 900" %) (:warnings r)))))
  (testing "a probe that found no row is :empty"
    (is (= :empty (:readiness (#'cs/derive-readiness
                               {:lsp-up? true :carto-store? true :indexed-forms 0
                                :indexed-forms-populated? false}))))))

(deftest get-status-exposes-cached-fields
  (binding [cs/*count-cache-path* (tmp-path) cs/*count-wait-ms* 20 cs/*count-ttl-ms* 0
            cs/*now-ms* (constantly 5000)]
    (#'cs/remember-count! "p" 11)
    (let [gate (promise)]
      (with-store {:count-fn (fn [& _] @gate 12) :query-fn one-row}
        #(let [s (cs/get-status "p")]
           (is (= 11 (:indexed-forms-cached s)))
           (is (= 5000 (:cached-at s)))
           (is (= 0 (:cached-age-ms s)))
           (is (true? (:indexed-forms-pending? s)))
           (deliver gate true)
           (await-cache "p" 12))))))
