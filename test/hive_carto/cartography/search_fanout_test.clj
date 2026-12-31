;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.search-fanout-test
  "Card [CWF-5] 20261217155748-599c5b85 (folds 20260914153742-0136f56a):
   a multi-search embeds each distinct query ONCE across N scopes, the N
   scope searches overlap in time, results are unchanged, and a write to
   file A leaves the catalog rows of file B warm.

   Every seam is a port or a dynamic var: the embedder is
   `query-embed/*embed-fn*`, the scope search the injectable :semantic-fn
   collector. No with-redefs."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.embed-cache :as embed-cache]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.query-embed :as qembed]
            [hive-carto.cartography.read-model :as rm]
            [hive-carto.cartography.vectordb.base :as base]
            [hive-carto.runtime.ports :as ports]))

(use-fixtures :each (fn [t]
                      (embed-cache/clear!)
                      (rm/clear!)
                      (try (t) (finally (embed-cache/clear!) (rm/clear!)))))

(defn- counting-embedder
  "-> [embed-fn texts-seen]: answers one 4-wide vector per text."
  []
  (let [seen (atom [])]
    [(fn [texts] (swap! seen into texts) (mapv (fn [t] (vec (repeat 4 (double (count t))))) texts))
     seen]))

(defn- recording-semantic
  "A :semantic-fn that records each call's [start end vector] and sleeps
   `ms`, answering one hit per scope whose name is the scope."
  [log ms]
  (fn [{:keys [query scope vectors]}]
    (let [t0 (System/nanoTime)
          v  (get vectors (ms/shaped-query query 100))]
      (Thread/sleep (long ms))
      (swap! log conj {:scope scope :query query :start t0 :end (System/nanoTime) :vector v})
      [{:qn (str "a." scope "/f") :ns (str "a." scope) :name "f" :score 0.5
        :form-type "defn" :file (str "/" scope "/f.clj") :line 1}])))

(def ^:private scopes ["s1" "s2" "s3" "s4" "s5" "s6"])

(defn- run-search [log ms params]
  (ms/multi-search (merge {:scopes scopes :query "retry backoff" :limit 50
                           :modes ["semantic"]}
                          params)
                   (assoc ms/default-collectors :semantic-fn (recording-semantic log ms))))

(deftest one-embed-per-distinct-query-across-n-scopes
  (let [[embed seen] (counting-embedder)
        log          (atom [])]
    (binding [qembed/*embed-fn* embed]
      (run-search log 0 {:queries ["retry backoff" "rate limit" "rate limit"]}))
    (testing "two distinct queries -> two embeds, not 2 x 6"
      (is (= 2 (count @seen)))
      (is (= (count (distinct @seen)) (count @seen))))
    (testing "every scope search received the vector of its query"
      (is (= (* 2 (count scopes)) (count @log)))
      (is (every? (comp seq :vector) @log)))
    (testing "a repeated request embeds nothing (text-hash cache)"
      (reset! seen [])
      (binding [qembed/*embed-fn* embed]
        (run-search log 0 {:queries ["retry backoff" "rate limit"]}))
      (is (= [] @seen)))))

(deftest the-scope-searches-overlap-in-time
  (let [[embed _] (counting-embedder)
        log       (atom [])]
    (binding [qembed/*embed-fn* embed]
      (run-search log 200 {}))
    (let [rows      @log
          first-end (apply min (map :end rows))
          overlap   (count (filter #(< (:start %) first-end) rows))]
      (is (= (count scopes) (count rows)))
      (is (< 1 overlap) "more than one scope search was running before the first one ended"))))

(deftest results-are-unchanged-by-the-fan-out
  (testing "the concurrent leg ranks exactly as the sequential reference would"
    (let [[embed _] (counting-embedder)
          log       (atom [])
          ans       (binding [qembed/*embed-fn* embed] (run-search log 0 {}))
          reference (ms/merge-and-rank
                     {:hits  (for [s scopes]
                               (ms/semantic-hit->hit s {:qn (str "a." s "/f") :ns (str "a." s)
                                                        :name "f" :score 0.5 :form-type "defn"
                                                        :file (str "/" s "/f.clj") :line 1}))
                      :limit 50})]
      (is (= (mapv :qn reference) (mapv :qn (:results ans))))
      (is (= (mapv :score reference) (mapv :score (:results ans))))
      (is (= [] (:errors ans))))))

(deftest a-failing-scope-is-isolated-and-reported-in-scope-order
  (let [[embed _] (counting-embedder)
        coll      (assoc ms/default-collectors
                         :semantic-fn (fn [{:keys [scope]}]
                                        (if (#{"s2" "s5"} scope)
                                          (throw (ex-info "boom" {}))
                                          [{:qn (str "a/" scope) :ns "a" :name scope :score 0.4}])))
        ans       (binding [qembed/*embed-fn* embed]
                    (ms/multi-search {:scopes scopes :query "q" :modes ["semantic"]} coll))]
    (is (= ["s2" "s5"] (mapv :scope (:errors ans))))
    (is (= 4 (:count ans)))))

(deftest an-embedder-that-fails-leaves-the-store-to-embed
  (let [log (atom [])
        ans (binding [qembed/*embed-fn* (fn [_] (throw (ex-info "down" {})))]
              (run-search log 0 {}))]
    (is (= (count scopes) (:count ans)))
    (is (every? (comp nil? :vector) @log) "no vector is handed down; each search embeds as before")))

(deftest the-query-embed-goes-through-the-interactive-port-only
  (let [calls (atom [])
        vec4  (fn [texts] (mapv (fn [_] [1.0 0.0 0.0 0.0]) texts))]
    (testing "the interactive port carries the query; the bulk port is never called"
      (ports/with-ports {:embedding/embed-interactive
                         (fn [t texts] (swap! calls conj [:interactive t]) (vec4 texts))
                         :embedding/embed-batch
                         (fn [t texts] (swap! calls conj [:batch t]) (vec4 texts))}
        (is (= {"q one" [1.0 0.0 0.0 0.0]} (qembed/vectors ["q one"]))))
      (is (= [[:interactive :carto-snippet]] @calls)))
    (testing "a host with only the bulk port answers {}: no fallback to the :batch lane"
      (reset! calls [])
      (embed-cache/clear!)
      (ports/with-ports {:embedding/embed-batch
                         (fn [t texts] (swap! calls conj [:batch t]) (vec4 texts))}
        (is (= {} (qembed/vectors ["q two"]))))
      (is (= [] @calls)))))

(deftest a-slow-embedder-degrades-to-no-vectors-within-the-deadline
  (let [log (atom [])
        t0  (System/nanoTime)
        ans (binding [qembed/*embed-fn*        (fn [texts] (Thread/sleep 2000)
                                                 (mapv (fn [_] [1.0]) texts))
                      qembed/*embed-timeout-ms* 100]
              (run-search log 0 {}))
        ms  (/ (- (System/nanoTime) t0) 1e6)]
    (is (< ms 1500) "the search does not wait for the slow provider")
    (is (= (count scopes) (:count ans)))
    (is (every? (comp nil? :vector) @log) "every store embeds its own query")))

(deftest the-fan-out-knobs-come-from-config
  (is (= 8 (ms/scope-concurrency)) "default :search-scope-concurrency")
  (is (= 3 (binding [ms/*scope-concurrency* 3] (ms/scope-concurrency))))
  (is (= 2 (:permits @qembed/embed-gate)) "default :query-embed-concurrency"))

;; -----------------------------------------------------------------------------
;; Per-file catalog invalidation
;; -----------------------------------------------------------------------------

(def ^:private rows-a [{:id "a1" :tags ["carto" "qn:x/a" "file:/p/src/a.clj"]}])
(def ^:private rows-b [{:id "b1" :tags ["carto" "qn:x/b" "file:/p/src/b.clj"]}
                       {:id "b2" :tags ["carto" "qn:x/b2" "file:/p/src/b.clj"]}])

(deftest a-write-to-file-a-leaves-file-b-warm
  (let [scrolls     (atom 0)
        file-reads  (atom [])
        loader      (fn [] (swap! scrolls inc) (into rows-a rows-b))
        a2          {:id "a2" :tags ["carto" "qn:x/a2" "file:/p/src/a.clj"]}
        file-loader (fn [files] (swap! file-reads conj files) [a2])
        read        #(rm/entries-with ["p"] 1000 loader {:source ::src :file-loader file-loader})]
    (read)
    (testing "a write that names file A (relative, as stored) dirties only A"
      (base/noting-write [{:project-id "p" :tags ["carto" "file:src/a.clj"]}] (constantly nil))
      (let [ans (read)]
        (is (= 1 @scrolls) "no whole-scope scroll")
        (is (= [["/p/src/a.clj"]] @file-reads) "only file A is re-read")
        (is (= 1 (:patched-files ans)))
        (is (= (set (map :id (concat rows-b [a2]))) (set (map :id (:entries ans)))))
        (is (some #(identical? % (first rows-b)) (:entries ans)) "file B's rows are the very same, warm")))
    (testing "the patched catalog then answers directly"
      (is (:cached? (read)))
      (is (nil? (:patched-files (read))))
      (is (= 1 (count @file-reads))))
    (testing "a write that cannot name its files still invalidates the scope"
      (rm/note-write! "p")
      (binding [rm/*stale-wait-ms* 60000] (read))
      (is (= 2 @scrolls)))))

(deftest a-per-file-write-still-changes-the-generation-token
  (let [before (rm/generation-token ["p"])]
    (rm/note-write! "p" ["/p/src/a.clj"])
    (is (not= before (rm/generation-token ["p"])))))

(deftest a-file-loader-that-does-not-answer-falls-back-to-the-scroll
  (let [scrolls (atom 0)
        loader  (fn [] (swap! scrolls inc) (into rows-a rows-b))
        read    #(rm/entries-with ["p"] 1000 loader {:source ::src2 :file-loader (constantly nil)})]
    (read)
    (rm/note-write! "p" ["/p/src/a.clj"])
    (binding [rm/*stale-wait-ms* 60000] (read))
    (is (= 2 @scrolls))))
