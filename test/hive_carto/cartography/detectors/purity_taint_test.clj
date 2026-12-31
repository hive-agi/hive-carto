;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.purity-taint-test
  "Tests for the :purity-taint detector.

   Three layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :purity-taint with a valid :run-fn under the core registry.

     2. Pure helpers — `effect-of-callee`, `build-callee-index`,
        `direct-effects`, `compute-effect-sets`, `format-reason`,
        `rows->candidates` — exercised on synthetic inputs without
        touching the carto-store.

     3. Pure aggregation (`rows->candidates`) — synthetic graphs with
        known taint topology, asserts canonical row shape, drop-pure
        rule, DESC sort by confidence, and direct-vs-transitive
        confidence split.

   No carto-store coupling: the impure helpers are reached only
   indirectly through the empty-scope run-fn smoke test."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.purity-taint :as pt]))

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest purity-taint-registers-itself
  (testing "loading purity-taint ns registers :purity-taint with the core registry"
    (let [entry (detectors/get-detector :purity-taint)]
      (is (some? entry) "registry must contain :purity-taint")
      (is (= "purity-taint" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest purity-taint-listed
  (testing "list-detectors enumerates :purity-taint"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "purity-taint")))))

;; =============================================================================
;; effect-of-callee — pure lookup
;; =============================================================================

(deftest effect-of-callee-known-state
  (is (= :state (pt/effect-of-callee "clojure.core/atom")))
  (is (= :state (pt/effect-of-callee "clojure.core/swap!")))
  (is (= :state (pt/effect-of-callee "clojure.core/deref"))))

(deftest effect-of-callee-known-clock
  (is (= :clock (pt/effect-of-callee "java.time.Instant/now")))
  (is (= :clock (pt/effect-of-callee "System/currentTimeMillis")))
  (is (= :clock (pt/effect-of-callee "Thread/sleep"))))

(deftest effect-of-callee-known-io
  (is (= :io (pt/effect-of-callee "clojure.core/println")))
  (is (= :io (pt/effect-of-callee "clojure.core/slurp")))
  (is (= :io (pt/effect-of-callee "clojure.java.shell/sh"))))

(deftest effect-of-callee-known-network
  (is (= :network (pt/effect-of-callee "java.net.URL/.")))
  (is (= :network (pt/effect-of-callee "java.net.InetAddress/getByName"))))

(deftest effect-of-callee-unknown
  (testing "unknown qn → nil"
    (is (nil? (pt/effect-of-callee "ns/pure-fn")))
    (is (nil? (pt/effect-of-callee "clojure.core/inc")))
    (is (nil? (pt/effect-of-callee "")))))

(deftest effect-of-callee-non-string
  (testing "non-string input → nil (no throw)"
    (is (nil? (pt/effect-of-callee nil)))
    (is (nil? (pt/effect-of-callee :keyword)))
    (is (nil? (pt/effect-of-callee 42)))))

;; =============================================================================
;; build-callee-index — edge-list → adjacency
;; =============================================================================

(deftest build-callee-index-empty
  (is (= {} (pt/build-callee-index []))))

(deftest build-callee-index-merges
  (testing "duplicate callers merge into one entry; callees collapse to set"
    (is (= {"a" #{"b" "c"} "b" #{"c"}}
           (pt/build-callee-index [["a" "b"] ["a" "c"] ["b" "c"]])))))

(deftest build-callee-index-self-edge
  (testing "self-edges are preserved (not silently dropped)"
    (is (= {"a" #{"a"}} (pt/build-callee-index [["a" "a"]])))))

;; =============================================================================
;; direct-effects — only one hop
;; =============================================================================

(deftest direct-effects-flags-direct-only
  (testing "qns whose direct callees include impure roots are flagged"
    (let [idx {"ns/foo" #{"clojure.core/atom" "ns/bar"}
               "ns/bar" #{"ns/baz"}
               "ns/baz" #{}}]
      (is (= {"ns/foo" #{:state}}
             (pt/direct-effects idx))))))

(deftest direct-effects-multi-tag
  (testing "a qn with multiple direct impure callees collects all tags"
    (let [idx {"ns/foo" #{"clojure.core/atom" "java.time.Instant/now"
                          "clojure.core/println"}}]
      (is (= {"ns/foo" #{:state :clock :io}}
             (pt/direct-effects idx))))))

(deftest direct-effects-pure-omitted
  (testing "qns calling only pure callees are absent from result"
    (let [idx {"ns/pure" #{"ns/other" "clojure.core/inc"}}]
      (is (= {} (pt/direct-effects idx))))))

;; =============================================================================
;; compute-effect-sets — full BFS taint propagation
;; =============================================================================

(deftest compute-effect-sets-direct
  (testing "qn directly calls impure root → :direct? true"
    (let [idx {"ns/a" #{"clojure.core/atom"}}
          out (pt/compute-effect-sets ["ns/a"] idx)]
      (is (= #{:state} (get-in out ["ns/a" :effects])))
      (is (true? (get-in out ["ns/a" :direct?]))))))

(deftest compute-effect-sets-transitive
  (testing "chain a→b→atom → a tags :state :direct? false; b tags :state :direct? true"
    (let [idx {"ns/a" #{"ns/b"}
               "ns/b" #{"clojure.core/atom"}}
          out (pt/compute-effect-sets ["ns/a" "ns/b"] idx)]
      (is (= #{:state} (get-in out ["ns/a" :effects])))
      (is (false? (get-in out ["ns/a" :direct?])))
      (is (= #{:state} (get-in out ["ns/b" :effects])))
      (is (true? (get-in out ["ns/b" :direct?]))))))

(deftest compute-effect-sets-multi-tag
  (testing "qn with two direct impure callees collects union"
    (let [idx {"ns/x" #{"clojure.core/atom" "java.time.Instant/now"}}
          out (pt/compute-effect-sets ["ns/x"] idx)]
      (is (= #{:state :clock} (get-in out ["ns/x" :effects])))
      (is (true? (get-in out ["ns/x" :direct?]))))))

(deftest compute-effect-sets-mixed-direct-transitive
  (testing "a directly calls atom AND transitively reaches println via b → still :direct? true"
    (let [idx {"ns/a" #{"clojure.core/atom" "ns/b"}
               "ns/b" #{"clojure.core/println"}}
          out (pt/compute-effect-sets ["ns/a"] idx)]
      (is (= #{:state :io} (get-in out ["ns/a" :effects])))
      (is (true? (get-in out ["ns/a" :direct?])) "direct? sticks once any tag was direct"))))

(deftest compute-effect-sets-pure-omitted
  (testing "pure qns are absent from result map"
    (let [idx {"ns/pure" #{"clojure.core/inc" "ns/other"}
               "ns/other" #{"clojure.core/+"}}
          out (pt/compute-effect-sets ["ns/pure" "ns/other"] idx)]
      (is (= {} out)))))

(deftest compute-effect-sets-empty-graph
  (is (= {} (pt/compute-effect-sets [] {})))
  (is (= {} (pt/compute-effect-sets ["ns/a"] {}))))

;; =============================================================================
;; format-reason — alphabetical tag rendering
;; =============================================================================

(deftest format-reason-direct
  (is (= "Effect-tainted: state (direct call)"
         (pt/format-reason {:effects #{:state} :direct? true}))))

(deftest format-reason-transitive
  (is (= "Effect-tainted: state (transitive)"
         (pt/format-reason {:effects #{:state} :direct? false}))))

(deftest format-reason-multi-tag-alphabetical
  (testing "multi-tag effects render alphabetical for stable diffs"
    (is (= "Effect-tainted: clock,io,state (transitive)"
           (pt/format-reason {:effects #{:state :clock :io} :direct? false})))))

;; =============================================================================
;; rows->candidates — canonical shape + topology
;; =============================================================================

(defn- canonical-row?
  "True when `r` carries the five mandatory carto-detector keys + the
   purity-taint-specific :effect-set with the right value types."
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r))   (string? (:file r)))
       (or (nil? (:line r))   (integer? (:line r)))
       (string? (:reason r))
       (set? (:effect-set r))
       (every? keyword? (:effect-set r))))

(def ^:private sample-rows
  [{:qn "ns/A" :file "/a" :line 1}
   {:qn "ns/B" :file "/b" :line 1}
   {:qn "ns/C" :file "/c" :line 1}
   {:qn "ns/D" :file "/d" :line 1}])

(def ^:private sample-effect-map
  {"ns/A" {:effects #{:state} :direct? true}
   "ns/B" {:effects #{:clock} :direct? false}
   "ns/C" {:effects #{:io}    :direct? true}})
   ;; ns/D pure → omitted

(deftest rows->candidates-empty
  (testing "no rows + no effect-map → empty vec"
    (is (= [] (pt/rows->candidates [] {})))))

(deftest rows->candidates-canonical-shape
  (testing "every emitted row carries the canonical keys"
    (let [out (pt/rows->candidates sample-rows sample-effect-map)]
      (is (every? canonical-row? out)))))

(deftest rows->candidates-direct-confidence
  (testing "direct taint → confidence 1.0"
    (let [out (pt/rows->candidates sample-rows sample-effect-map)
          row (first (filter #(= "ns/A" (:qn %)) out))]
      (is (= 1.0 (:confidence row))))))

(deftest rows->candidates-transitive-confidence
  (testing "transitive-only taint → confidence 0.95"
    (let [out (pt/rows->candidates sample-rows sample-effect-map)
          row (first (filter #(= "ns/B" (:qn %)) out))]
      (is (= 0.95 (:confidence row))))))

(deftest rows->candidates-drops-pure
  (testing "pure rows (no effect-map entry) are dropped"
    (let [out (pt/rows->candidates sample-rows sample-effect-map)
          qns (into #{} (map :qn) out)]
      (is (= 3 (count out)))
      (is (not (contains? qns "ns/D"))))))

(deftest rows->candidates-desc-sort-then-qn
  (testing "rows sorted by :confidence DESC, then :qn ASC for stability"
    (let [out  (pt/rows->candidates sample-rows sample-effect-map)
          confs (mapv :confidence out)
          qns   (mapv :qn out)]
      (is (= confs [1.0 1.0 0.95]))
      (is (= qns   ["ns/A" "ns/C" "ns/B"]) "ties broken by qn ASC"))))

(deftest rows->candidates-effect-set-roundtrip
  (testing ":effect-set on the row matches the input map"
    (let [out (pt/rows->candidates sample-rows sample-effect-map)
          row (first (filter #(= "ns/B" (:qn %)) out))]
      (is (= #{:clock} (:effect-set row))))))

;; =============================================================================
;; build-call-edges — exception-free contract
;; =============================================================================

(deftest build-call-edges-empty-scope
  (testing "empty rows produce empty edges"
    (is (= [] (pt/build-call-edges [] "noproject")))))

;; =============================================================================
;; run-fn — empty / blank scope smoke
;; =============================================================================

(deftest run-fn-returns-vector-on-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (pt/run-fn {})))
    (is (= [] (pt/run-fn {:scope nil})))
    (is (= [] (pt/run-fn {:scope "   "})))))
