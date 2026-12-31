;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.anchor-annotate-test
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.anchor-annotate :as annotate]
            [hive-contracts.ports :as p]
            [hive-contracts.registry :as contracts]))

;; =============================================================================
;; Stubs — injected through the real port, per the DIP-tests axiom
;; =============================================================================

(defrecord StubAnchors [anchors]
  p/IMemoryAnchors
  (anchors-for [_ _query] {:anchors anchors})
  (anchor-write! [_ as] {:written (count as) :skipped 0}))

(defrecord SlowAnchors [sleep-ms]
  p/IMemoryAnchors
  (anchors-for [_ _query]
    (Thread/sleep (long sleep-ms))
    {:anchors {"x" [{:id "m1" :target "x"}]}})
  (anchor-write! [_ _as] {:written 0}))

(defrecord ThrowingAnchors []
  p/IMemoryAnchors
  (anchors-for [_ _query] (throw (ex-info "provider exploded" {})))
  (anchor-write! [_ _as] (throw (ex-info "provider exploded" {}))))

(defn- clean-seam
  "Unregister the anchors port and close the breaker around each test."
  [f]
  (contracts/unregister! :IMemoryAnchors)
  (annotate/reset-breaker!)
  (try (f)
       (finally
         (contracts/unregister! :IMemoryAnchors)
         (annotate/reset-breaker!))))

(use-fixtures :each clean-seam)

(def ^:private call {:command "carto_definition" :params {:qn "a.b/c" :scope "s"}})

;; =============================================================================
;; The safety property the 70 text-result callers depend on
;; =============================================================================

(deftest decorate-is-identity-when-no-provider-is-registered
  (testing "an unbound port leaves the payload untouched, by identity"
    (binding [annotate/*carto-call* call]
      (doseq [data [{} {:a 1} {:qn "a.b/c" :rows [1 2 3]} {:memory-anchors :preexisting}]]
        (is (identical? data (annotate/decorate data))))))

  (testing "identity holds with no carto call bound at all"
    (let [data {:a 1}]
      (is (identical? data (annotate/decorate data)))))

  (testing "non-map payloads are never touched, provider or not"
    (contracts/register! :IMemoryAnchors (->StubAnchors {"a.b/c" [{:id "m1" :target "a.b/c"}]}))
    (binding [annotate/*carto-call* call]
      (doseq [data ["a string" [1 2 3] nil 42]]
        (is (identical? data (annotate/decorate data)))))))

(deftest decorate-is-identity-when-the-provider-answers-empty
  (testing "an empty anchors map adds no key"
    (contracts/register! :IMemoryAnchors (->StubAnchors {}))
    (binding [annotate/*carto-call* call]
      (let [data {:a 1}]
        (is (identical? data (annotate/decorate data)))))))

(deftest decorate-is-identity-when-the-call-has-no-targets
  (testing "params carrying no addressable string yield no query"
    (contracts/register! :IMemoryAnchors (->StubAnchors {"a.b/c" [{:id "m1" :target "a.b/c"}]}))
    (binding [annotate/*carto-call* {:command "carto_status" :params {:limit 10}}]
      (let [data {:a 1}]
        (is (identical? data (annotate/decorate data)))))))

;; =============================================================================
;; The active path
;; =============================================================================

(deftest decorate-attaches-anchors-when-the-provider-answers
  (testing "a non-empty answer is folded in under :memory-anchors"
    (let [rows {"a.b/c" [{:id "20260101010101-abcdef01" :target "a.b/c" :type :decision}]}]
      (contracts/register! :IMemoryAnchors (->StubAnchors rows))
      (binding [annotate/*carto-call* call]
        (let [out (annotate/decorate {:a 1})]
          (is (= rows (:memory-anchors out)))
          (is (= 1 (:a out)) "the original payload survives"))))))

(deftest targets-are-derived-from-addressable-params
  (testing "string and collection params both contribute"
    (is (= ["a.b/c"] (annotate/targets-for {:params {:qn "a.b/c"}})))
    (is (= ["/x.clj" "/y.clj"]
           (annotate/targets-for {:params {:paths ["/x.clj" "/y.clj"]}}))))

  (testing "targets follow the declared param order, not the map's"
    (is (= ["a.b/c" "/f.clj"]
           (annotate/targets-for {:params {:file "/f.clj" :qn "a.b/c"}}))))

  (testing "duplicates across params collapse"
    (is (= ["/f.clj"]
           (annotate/targets-for {:params {:file "/f.clj" :path "/f.clj"}}))))

  (testing "blanks, non-addressable keys and nil calls yield nothing"
    (is (= [] (annotate/targets-for {:params {:qn "  " :limit 3}})))
    (is (= [] (annotate/targets-for {:params {:content "a big blob"}})))
    (is (= [] (annotate/targets-for nil))))

  (testing "targets are capped"
    (let [many (mapv #(str "/f" % ".clj") (range 100))]
      (is (= annotate/max-targets
             (count (annotate/targets-for {:params {:paths many}})))))))

;; =============================================================================
;; Failure containment
;; =============================================================================

(deftest a-slow-provider-cannot-delay-the-response
  (testing "a provider past the deadline yields identity, within budget"
    (contracts/register! :IMemoryAnchors (->SlowAnchors (* 20 annotate/deadline-ms)))
    (binding [annotate/*carto-call* call]
      (let [data {:a 1}
            t0 (System/currentTimeMillis)
            out (annotate/decorate data)
            elapsed (- (System/currentTimeMillis) t0)]
        (is (identical? data out))
        (is (< elapsed (* 10 annotate/deadline-ms))
            (str "decorate took " elapsed "ms"))
        (is (pos? (:failures (annotate/breaker-state))))))))

(deftest a-throwing-provider-cannot-break-the-response
  (testing "an exception yields identity and counts as a failure"
    (contracts/register! :IMemoryAnchors (->ThrowingAnchors))
    (binding [annotate/*carto-call* call]
      (let [data {:a 1}]
        (is (identical? data (annotate/decorate data)))
        (is (pos? (:failures (annotate/breaker-state))))))))

(deftest the-breaker-opens-and-then-short-circuits
  (testing "consecutive failures open the breaker"
    (contracts/register! :IMemoryAnchors (->ThrowingAnchors))
    (binding [annotate/*carto-call* call]
      (dotimes [_ annotate/breaker-threshold] (annotate/decorate {:a 1})))
    (is (pos? (:open-until (annotate/breaker-state)))))

  (testing "while open, even a healthy provider is skipped"
    (contracts/register! :IMemoryAnchors
                         (->StubAnchors {"a.b/c" [{:id "m1" :target "a.b/c"}]}))
    (binding [annotate/*carto-call* call]
      (let [data {:a 1}]
        (is (identical? data (annotate/decorate data))))))

  (testing "resetting the breaker restores decoration"
    (annotate/reset-breaker!)
    (binding [annotate/*carto-call* call]
      (is (some? (:memory-anchors (annotate/decorate {:a 1})))))))

;; =============================================================================
;; Noop port shape
;; =============================================================================

(deftest the-noop-provider-is-additively-neutral
  (testing "the degraded answers carry no error envelope"
    (is (= {:anchors {}} (contracts/anchors-for {:targets ["a"]})))
    (is (= 0 (:written (contracts/anchor-write! [{:id "m" :target "a"}]))))))
