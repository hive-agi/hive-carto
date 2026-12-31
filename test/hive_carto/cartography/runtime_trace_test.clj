;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.runtime-trace-test
  "Trifecta tests (unit + property + golden) for U4.2 Runtime-Trace
   Fused Layer.

   Layers:
     1. Pure helpers — confidence, shape inference, accumulator merge.
     2. Recorder protocol — InMemoryRecorder semantics, idempotency
        of reset, snapshot isolation.
     3. Instrumentation — alter-var-root wrap/unwrap is reversible
        and observation-faithful.
     4. Projection — snapshot→edge-maps + snapshot→qn-shapes obey
        filter contracts and produce canonical scan.clj edge shape.
     5. Property — confidence monotonicity, merge-snapshots
        commutativity / associativity / identity.
     6. Golden — full record / instrument / snapshot / project
        roundtrip on a fixture call graph."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.runtime-trace :as rt]))

;; =============================================================================
;; Layer 1 — pure helpers: confidence
;; =============================================================================

(deftest confidence-zero-when-no-calls
  (testing "no evidence → 0 confidence"
    (is (= 0.0 (rt/confidence 0 0)))
    (is (= 0.0 (rt/confidence 0 7)))
    (is (= 0.0 (rt/confidence -5 0)))))

(deftest confidence-bounded
  (testing "confidence ∈ [0, MAX-RUNTIME-CONFIDENCE]"
    (let [c1 (rt/confidence 1 0)
          c2 (rt/confidence 1000 0)
          c3 (rt/confidence 1000000 0)]
      (is (and (>= c1 0.0) (<= c1 rt/MAX-RUNTIME-CONFIDENCE)))
      (is (and (>= c2 0.0) (<= c2 rt/MAX-RUNTIME-CONFIDENCE)))
      (is (and (>= c3 0.0) (<= c3 rt/MAX-RUNTIME-CONFIDENCE))))))

(deftest confidence-monotonic-in-calls
  (testing "more calls (zero errors) → strictly higher confidence"
    (is (< (rt/confidence 1     0)
           (rt/confidence 10    0)
           (rt/confidence 100   0)
           (rt/confidence 1000  0)
           (rt/confidence 10000 0)))))

(deftest confidence-degrades-with-errors
  (testing "errors penalise — full-error → 0 confidence"
    (is (= 0.0 (rt/confidence 1000 1000)))
    (is (< (rt/confidence 1000 100)
           (rt/confidence 1000 0)))))

(deftest call-weight-saturates
  (testing "call-weight grows with calls but stays < 1.0"
    (is (= 0.0 (rt/call-weight 0)))
    (is (< (rt/call-weight 1) (rt/call-weight 100) (rt/call-weight 1e6) 1.0))))

(deftest error-rate-clamped
  (testing "error-rate ∈ [0, 1]"
    (is (= 0.0 (rt/error-rate 0 0)))
    (is (= 0.0 (rt/error-rate 0 5)))
    (is (= 0.0 (rt/error-rate 100 0)))
    (is (= 0.5 (rt/error-rate 100 50)))
    (is (= 1.0 (rt/error-rate 100 100)))
    (is (= 1.0 (rt/error-rate 100 999)) "errors > calls clamps to 1.0")))

;; =============================================================================
;; Layer 1 — pure helpers: shape inference
;; =============================================================================

(deftest infer-shape-tag-bucketization
  (is (= :nil      (rt/infer-shape-tag nil)))
  (is (= :keyword  (rt/infer-shape-tag :foo)))
  (is (= :symbol   (rt/infer-shape-tag 'sym)))
  (is (= :boolean  (rt/infer-shape-tag true)))
  (is (= :boolean  (rt/infer-shape-tag false)))
  (is (= :number   (rt/infer-shape-tag 42)))
  (is (= :number   (rt/infer-shape-tag 3.14)))
  (is (= :string   (rt/infer-shape-tag "hi")))
  (is (= :map      (rt/infer-shape-tag {:a 1})))
  (is (= :Result   (rt/infer-shape-tag {:ok 1})))
  (is (= :Result   (rt/infer-shape-tag {:err "boom"})))
  (is (= :Result   (rt/infer-shape-tag {:hive-dsl/result :ok})))
  (is (= :vector   (rt/infer-shape-tag [1 2])))
  (is (= :set      (rt/infer-shape-tag #{1 2})))
  (is (= :seq      (rt/infer-shape-tag (list 1 2 3)))))

(deftest infer-shape-tag-other-fallback
  (is (= :other (rt/infer-shape-tag (Object.))))
  (is (= :other (rt/infer-shape-tag (java.util.Date.)))))

(deftest infer-arg-shapes-roundtrip
  (is (= [:keyword :map :vector] (rt/infer-arg-shapes [:k {:a 1} [1 2]])))
  (is (= []                       (rt/infer-arg-shapes nil)))
  (is (= []                       (rt/infer-arg-shapes []))))

;; =============================================================================
;; Layer 1 — accumulator merge
;; =============================================================================

(deftest merge-edge-observation-counts
  (let [obs1 {:ok? true  :duration-ns 100}
        obs2 {:ok? false :duration-ns 200}
        obs3 {:ok? true  :duration-ns 300}
        acc  (-> nil
                 (rt/merge-edge-observation obs1)
                 (rt/merge-edge-observation obs2)
                 (rt/merge-edge-observation obs3))]
    (is (= 3 (:calls   acc)))
    (is (= 1 (:errors  acc)))
    (is (= 3 (:sample-n acc)))
    (is (= 3 (count (:latency-ns acc))))))

(deftest merge-edge-observation-defaults-on-nil-acc
  (let [acc (rt/merge-edge-observation nil {})]
    (is (= 1 (:calls  acc)))
    (is (= 0 (:errors acc))) "default ok? = true"))

;; =============================================================================
;; Layer 2 — InMemoryRecorder
;; =============================================================================

(deftest recorder-record-and-snapshot
  (let [r (rt/make-in-memory-recorder "t1")]
    (rt/record! r {:caller-qn "ns/a" :callee-qn "ns/b"
                   :ok? true :duration-ns 100
                   :arg-shapes [:keyword] :return-shape :map})
    (rt/record! r {:caller-qn "ns/a" :callee-qn "ns/b"
                   :ok? false :duration-ns 200
                   :arg-shapes [:keyword] :return-shape :nil})
    (let [s (rt/snapshot r)]
      (testing "edges keyed by [caller callee]"
        (is (= #{["ns/a" "ns/b"]} (set (keys (:edges s)))))
        (is (= 2 (get-in s [:edges ["ns/a" "ns/b"] :calls])))
        (is (= 1 (get-in s [:edges ["ns/a" "ns/b"] :errors]))))
      (testing "qn aggregator collects shape vocab"
        (is (contains? (:qns s) "ns/a"))
        (is (= #{[:keyword]} (get-in s [:qns "ns/a" :arg-shapes])))
        (is (= #{:map :nil}  (get-in s [:qns "ns/a" :return-shapes])))))))

(deftest recorder-self-edge-skipped
  (let [r (rt/make-in-memory-recorder)]
    (rt/record! r {:caller-qn "ns/loop" :callee-qn "ns/loop" :ok? true})
    (let [s (rt/snapshot r)]
      (is (empty? (:edges s)) "self-edges contribute to qns but not edges")
      (is (= 1 (get-in s [:qns "ns/loop" :calls]))))))

(deftest recorder-record-tolerates-bad-input
  (let [r (rt/make-in-memory-recorder)]
    (testing "missing caller-qn → no-op (no throw)"
      (is (nil? (rt/record! r {:callee-qn "ns/b" :ok? true})))
      (is (= {} (:edges (rt/snapshot r))))
      (is (= {} (:qns   (rt/snapshot r)))))))

(deftest recorder-snapshot-isolated
  (let [r  (rt/make-in-memory-recorder)
        _  (rt/record! r {:caller-qn "ns/a" :callee-qn "ns/b" :ok? true})
        s1 (rt/snapshot r)
        _  (rt/record! r {:caller-qn "ns/a" :callee-qn "ns/b" :ok? true})
        s2 (rt/snapshot r)]
    (is (= 1 (get-in s1 [:edges ["ns/a" "ns/b"] :calls])))
    (is (= 2 (get-in s2 [:edges ["ns/a" "ns/b"] :calls])))))

(deftest recorder-reset
  (let [r (rt/make-in-memory-recorder)]
    (rt/record! r {:caller-qn "ns/a" :callee-qn "ns/b" :ok? true})
    (rt/reset!* r)
    (let [s (rt/snapshot r)]
      (is (= {} (:edges s)))
      (is (= {} (:qns   s))))))

(deftest recorder-id-stable
  (let [r1 (rt/make-in-memory-recorder "explicit-id")
        r2 (rt/make-in-memory-recorder)]
    (is (= "explicit-id" (rt/recorder-id r1)))
    (is (string? (rt/recorder-id r2)))
    (is (not= (rt/recorder-id r2) (rt/recorder-id r1)))))

;; =============================================================================
;; Layer 3 — instrumentation
;; =============================================================================

(defn ^:dynamic +sample-fn+ [x] (* 2 x))
(defn ^:dynamic +failing-fn+ [_] (throw (ex-info "boom" {})))

(deftest instrument-records-successful-calls
  (let [r (rt/make-in-memory-recorder)
        v #'+sample-fn+]
    (try
      (rt/instrument-var! r v)
      (is (= 6 (+sample-fn+ 3)))
      (is (= 8 (+sample-fn+ 4)))
      (let [s (rt/snapshot r)]
        (is (= 2 (get-in s [:qns "hive-carto.cartography.runtime-trace-test/+sample-fn+" :calls])))
        (is (contains?
             (get-in s [:qns "hive-carto.cartography.runtime-trace-test/+sample-fn+" :return-shapes])
             :number)))
      (finally
        (rt/un-instrument-var! v)))))

(deftest instrument-records-failures
  (let [r (rt/make-in-memory-recorder)
        v #'+failing-fn+]
    (try
      (rt/instrument-var! r v)
      (is (thrown? Exception (+failing-fn+ :x)))
      (let [s (rt/snapshot r)]
        (is (= 1 (get-in s [:qns "hive-carto.cartography.runtime-trace-test/+failing-fn+" :calls])))
        (is (= 1 (get-in s [:qns "hive-carto.cartography.runtime-trace-test/+failing-fn+" :errors]))))
      (finally
        (rt/un-instrument-var! v)))))

(deftest instrument-idempotent
  (let [r (rt/make-in-memory-recorder)
        v #'+sample-fn+]
    (try
      (rt/instrument-var! r v)
      (rt/instrument-var! r v)         ; second call must not double-wrap
      (+sample-fn+ 5)
      (let [s (rt/snapshot r)]
        (is (= 1 (get-in s [:qns "hive-carto.cartography.runtime-trace-test/+sample-fn+" :calls]))
            "Re-instrumenting must not double-record"))
      (finally
        (rt/un-instrument-var! v)))))

(deftest un-instrument-restores-original
  (let [r    (rt/make-in-memory-recorder)
        v    #'+sample-fn+
        orig @v]
    (rt/instrument-var! r v)
    (is (not (identical? orig @v)))
    (rt/un-instrument-var! v)
    (is (identical? orig @v) "un-instrument-var! must restore original root")))

(deftest with-recording-scoped
  (let [r (rt/make-in-memory-recorder)]
    (rt/with-recording r [#'+sample-fn+]
      (+sample-fn+ 1))
    (let [s (rt/snapshot r)]
      (is (pos? (get-in s [:qns "hive-carto.cartography.runtime-trace-test/+sample-fn+" :calls]))))
    (testing "after scope, var is restored"
      (is (not (contains? (set (rt/instrumented-vars)) #'+sample-fn+))))))

;; =============================================================================
;; Layer 4 — projection
;; =============================================================================

(deftest snapshot->edge-maps-shape
  (let [r        (rt/make-in-memory-recorder)
        _        (dotimes [_ 100]
                   (rt/record! r {:caller-qn "ns/caller" :callee-qn "ns/callee"
                                  :ok? true :duration-ns 50}))
        snap     (rt/snapshot r)
        name->id {"ns/caller" :id-1
                  "ns/callee" :id-2}
        edges    (rt/snapshot->edge-maps snap {:name->id name->id})]
    (is (= 1 (count edges)))
    (let [em (first edges)]
      (is (= :id-1                (:from em)) "from = caller-id")
      (is (= :id-2                (:to em)))
      (is (= :runtime-call        (:relation em)))
      (is (= :runtime             (:source-type em)))
      (is (and (>= (:confidence em) 0.0)
               (<= (:confidence em) rt/MAX-RUNTIME-CONFIDENCE)))
      (is (= 100 (get-in em [:observed :calls])))
      (is (= 0   (get-in em [:observed :errors])))
      (is (some? (get-in em [:observed :p99-ns]))))))

(deftest snapshot->edge-maps-filters-unknown-qns
  (let [r        (rt/make-in-memory-recorder)
        _        (rt/record! r {:caller-qn "known/a" :callee-qn "unknown/b" :ok? true})
        _        (rt/record! r {:caller-qn "unknown/c" :callee-qn "known/a" :ok? true})
        snap     (rt/snapshot r)
        name->id {"known/a" :id-known}
        edges    (rt/snapshot->edge-maps snap {:name->id name->id})]
    (is (empty? edges) "edges with non-indexed endpoints are dropped")))

(deftest snapshot->edge-maps-filters-self-edges
  ;; self-edges already filtered in record!, so test path is via
  ;; manual snapshot construction to prove the projection layer
  ;; ALSO drops them defensively.
  (let [snap     {:edges {["ns/x" "ns/x"] {:calls 5 :errors 0
                                           :latency-ns [10] :sample-n 5}}
                  :qns   {}}
        name->id {"ns/x" :id-x}
        edges    (rt/snapshot->edge-maps snap {:name->id name->id})]
    (is (empty? edges))))

(deftest snapshot->edge-maps-min-confidence-filter
  (let [r (rt/make-in-memory-recorder)]
    (rt/record! r {:caller-qn "weak/a" :callee-qn "weak/b" :ok? true})
    (let [snap     (rt/snapshot r)
          name->id {"weak/a" :id-a "weak/b" :id-b}
          all      (rt/snapshot->edge-maps snap {:name->id name->id})
          high     (rt/snapshot->edge-maps snap {:name->id       name->id
                                                 :min-confidence 0.9})]
      (is (= 1 (count all)))
      (is (empty? high) "single-call evidence is below 0.9 threshold"))))

(deftest snapshot->edge-maps-deterministic-order
  (let [r (rt/make-in-memory-recorder)]
    (rt/record! r {:caller-qn "ns/z" :callee-qn "ns/y" :ok? true})
    (rt/record! r {:caller-qn "ns/a" :callee-qn "ns/b" :ok? true})
    (rt/record! r {:caller-qn "ns/m" :callee-qn "ns/n" :ok? true})
    (let [snap     (rt/snapshot r)
          name->id {"ns/a" 1 "ns/b" 2 "ns/m" 3 "ns/n" 4 "ns/y" 5 "ns/z" 6}
          edges    (rt/snapshot->edge-maps snap {:name->id name->id})]
      (is (= [[1 2] [3 4] [6 5]]
             (mapv (juxt :from :to) edges))
          "Edges sorted by (caller-qn, callee-qn)"))))

(deftest snapshot->qn-shapes
  (let [r (rt/make-in-memory-recorder)]
    (rt/record! r {:caller-qn "ns/f" :ok? true
                   :arg-shapes [:keyword] :return-shape :Result})
    (rt/record! r {:caller-qn "ns/f" :ok? false
                   :arg-shapes [:keyword] :return-shape :nil})
    (let [snap (rt/snapshot r)
          rows (rt/snapshot->qn-shapes snap {:name->id {"ns/f" :id-f}})]
      (is (= 1 (count rows)))
      (let [row (first rows)]
        (is (= "ns/f"           (:qn row)))
        (is (= :id-f            (:node-id row)))
        (is (= 2                (:calls   row)))
        (is (= 1                (:errors  row)))
        (is (= #{[:keyword]}    (:arg-shapes row)))
        (is (= #{:Result :nil}  (:return-shapes row)))))))

;; =============================================================================
;; Layer 5 — properties
;; =============================================================================

(def gen-non-neg-long
  (gen/fmap #(max 0 %) gen/large-integer))

(defspec confidence-monotonic-in-calls-prop 50
  (prop/for-all [c1 (gen/choose 0 1000000)
                 d  (gen/choose 1 1000000)]
    (let [c2 (+ c1 d)]
      (<= (rt/confidence c1 0) (rt/confidence c2 0)))))

(defspec confidence-bounded-prop 100
  (prop/for-all [c gen-non-neg-long
                 e gen-non-neg-long]
    (let [v (rt/confidence c e)]
      (and (>= v 0.0) (<= v rt/MAX-RUNTIME-CONFIDENCE)))))

(defspec error-rate-bounded-prop 100
  (prop/for-all [c gen-non-neg-long
                 e gen-non-neg-long]
    (let [r (rt/error-rate c e)]
      (and (>= r 0.0) (<= r 1.0)))))

(defspec merge-edge-observation-monotonic-calls 50
  (prop/for-all [n (gen/choose 1 64)]
    (let [acc (reduce (fn [acc _] (rt/merge-edge-observation acc {:ok? true}))
                      nil
                      (range n))]
      (= n (:calls acc)))))

(def gen-snapshot
  (gen/let [n     (gen/choose 0 5)
            pairs (gen/vector (gen/tuple (gen/elements ["a" "b" "c"])
                                         (gen/elements ["x" "y" "z"])
                                         (gen/choose 1 100)
                                         (gen/choose 0  10))
                              n)]
    {:edges (into {}
                  (map (fn [[c1 c2 calls errors]]
                         [[c1 c2] {:calls calls :errors errors
                                   :latency-ns [] :sample-n calls}]))
                  pairs)
     :qns   {}}))

(defspec merge-snapshots-commutative 50
  (prop/for-all [a gen-snapshot b gen-snapshot]
    (= (-> (rt/merge-snapshots a b) (dissoc :captured-at))
       (-> (rt/merge-snapshots b a) (dissoc :captured-at)))))

(defspec merge-snapshots-identity 50
  (prop/for-all [a gen-snapshot]
    (= (-> (rt/merge-snapshots a {:edges {} :qns {}}) (dissoc :captured-at))
       (-> a (dissoc :captured-at)))))

(defspec merge-snapshots-associative 25
  (prop/for-all [a gen-snapshot
                 b gen-snapshot
                 c gen-snapshot]
    (= (-> (rt/merge-snapshots (rt/merge-snapshots a b) c) (dissoc :captured-at))
       (-> (rt/merge-snapshots a (rt/merge-snapshots b c)) (dissoc :captured-at)))))

;; =============================================================================
;; Layer 6 — golden roundtrip
;; =============================================================================

(defn ^:dynamic +golden-leaf+ [x] (inc x))
(defn ^:dynamic +golden-mid+  [x] (+golden-leaf+ (* 2 x)))
(defn ^:dynamic +golden-root+ [n]
  (reduce + (map +golden-mid+ (range n))))

(deftest golden-record-instrument-snapshot-project
  (let [r (rt/make-in-memory-recorder "golden")]
    (rt/with-recording r [#'+golden-leaf+ #'+golden-mid+ #'+golden-root+]
      (+golden-root+ 10))
    (let [snap     (rt/snapshot r)
          base     "hive-carto.cartography.runtime-trace-test/"
          leaf     (str base "+golden-leaf+")
          mid      (str base "+golden-mid+")
          root     (str base "+golden-root+")
          name->id {leaf 1 mid 2 root 3}
          edges    (rt/snapshot->edge-maps snap {:name->id name->id})
          qns      (rt/snapshot->qn-shapes  snap {:name->id name->id})]

      (testing "qn-level: every recorded qn appears in projection"
        (is (= #{leaf mid root} (set (map :qn qns))))
        (is (every? pos? (map :calls qns))))

      (testing "edge-level: every emitted edge has canonical schema"
        (is (every? (fn [em]
                      (and (contains? em :from)
                           (contains? em :to)
                           (= :runtime-call (:relation em))
                           (= :runtime (:source-type em))
                           (number? (:confidence em))
                           (map? (:observed em))
                           (every? (fn [k] (contains? (:observed em) k))
                                   [:calls :errors :p99-ns :sample-n])))
                    edges))))))
