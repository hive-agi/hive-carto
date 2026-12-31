;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.queries-helpers-test
  "Unit tests for the pure edge helpers extracted from
   `hive-carto.carto-editing.queries`.

   Each helper is side-effect free and takes already-fetched data, so the
   tests are plain `clojure.test` assertions against literal fixtures."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.queries :as q]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private id-a "entry-dispatch-001")
(def ^:private id-a-dup "entry-dispatch-002")
(def ^:private id-caller1 "entry-caller-001")
(def ^:private id-caller2 "entry-caller-002")
(def ^:private id-callee1 "entry-callee-001")
(def ^:private id-proto "entry-proto-001")

(def ^:private edge-dep-c1->a
  {:kg-edge/from id-caller1 :kg-edge/to id-a
   :kg-edge/relation :depends-on :kg-edge/confidence 0.9})

(def ^:private edge-dep-c2->a
  {:kg-edge/from id-caller2 :kg-edge/to id-a
   :kg-edge/relation :depends-on :kg-edge/confidence 0.8})

(def ^:private edge-dep-a->callee
  {:kg-edge/from id-a :kg-edge/to id-callee1
   :kg-edge/relation :depends-on :kg-edge/confidence 0.95})

(def ^:private edge-impl-a->proto
  {:kg-edge/from id-a :kg-edge/to id-proto
   :kg-edge/relation :implements :kg-edge/confidence 1.0})

(def ^:private edge-self-loop
  {:kg-edge/from id-a-dup :kg-edge/to id-a
   :kg-edge/relation :depends-on :kg-edge/confidence 0.5})

(def ^:private edge-noise
  {:kg-edge/from id-caller1 :kg-edge/to id-a
   :kg-edge/relation :co-accessed :kg-edge/confidence 0.3})

;; =============================================================================
;; entry-ids-of
;; =============================================================================

(deftest entry-ids-of-test
  (testing "nil input"
    (is (= [] (q/entry-ids-of nil))))

  (testing "empty map"
    (is (= [] (q/entry-ids-of {}))))

  (testing "plural :entry-ids wins when present"
    (is (= ["a" "b"] (q/entry-ids-of {:entry-ids ["a" "b"]
                                       :entry-id  "a"}))))

  (testing "plural :entry-ids is deduplicated"
    (is (= ["a" "b"] (q/entry-ids-of {:entry-ids ["a" "a" "b" "b" "a"]}))))

  (testing "falls back to singular :entry-id when plural absent/empty"
    (is (= ["solo"] (q/entry-ids-of {:entry-id "solo"})))
    (is (= ["solo"] (q/entry-ids-of {:entry-id  "solo"
                                     :entry-ids []}))))

  (testing "returns [] when neither key resolves"
    (is (= [] (q/entry-ids-of {:other :thing})))))

;; =============================================================================
;; union-edges
;; =============================================================================

(deftest union-edges-test
  (let [by-id {id-a     [edge-dep-c1->a edge-dep-c2->a]
               id-a-dup [edge-self-loop]}]

    (testing "returns all edges across every queried id"
      (is (= [edge-dep-c1->a edge-dep-c2->a edge-self-loop]
             (q/union-edges by-id [id-a id-a-dup]))))

    (testing "missing ids contribute nothing — no NPE"
      (is (= [edge-dep-c1->a edge-dep-c2->a]
             (q/union-edges by-id [id-a "unknown-id"]))))

    (testing "empty ids returns nil (let call sites treat as empty)"
      (is (nil? (q/union-edges by-id []))))

    (testing "empty by-id map still safe"
      (is (= [] (q/union-edges {} [id-a]))))))

;; =============================================================================
;; relation-pred
;; =============================================================================

(deftest relation-pred-test
  (let [depends-on? (q/relation-pred :depends-on)
        implements? (q/relation-pred :implements)]

    (testing "matches edges of requested relation"
      (is (true?  (depends-on? edge-dep-c1->a)))
      (is (false? (depends-on? edge-impl-a->proto)))
      (is (true?  (implements? edge-impl-a->proto))))

    (testing "filters mixed edge seq"
      (is (= [edge-dep-c1->a edge-dep-c2->a]
             (filter depends-on?
                     [edge-dep-c1->a edge-impl-a->proto edge-dep-c2->a]))))))

;; =============================================================================
;; not-endpoint-in?
;; =============================================================================

(deftest not-endpoint-in?-test
  (let [id-set     #{id-a id-a-dup}
        keep-from? (q/not-endpoint-in? :kg-edge/from id-set)
        keep-to?   (q/not-endpoint-in? :kg-edge/to   id-set)]

    (testing "rejects edges whose endpoint is inside the id-set"
      (is (false? (keep-from? edge-self-loop)))      ;; :from in set
      (is (false? (keep-to? edge-dep-c1->a))))       ;; :to   in set

    (testing "accepts edges whose endpoint is outside the id-set"
      (is (true?  (keep-from? edge-dep-c1->a)))      ;; :from outside
      (is (true?  (keep-to? edge-impl-a->proto))))   ;; :to   outside

    (testing "empty id-set keeps everything"
      (let [keep-all? (q/not-endpoint-in? :kg-edge/to #{})]
        (is (every? keep-all? [edge-dep-c1->a edge-impl-a->proto]))))))

;; =============================================================================
;; select-neighbors
;; =============================================================================

(deftest select-neighbors-callers-shape-test
  (testing "caller pipeline: filter :depends-on, drop self-loops, project :from"
    (let [edges   [edge-dep-c1->a edge-dep-c2->a edge-self-loop
                   edge-impl-a->proto edge-noise]
          row-of  (fn [nid conf] {:neighbor nid :conf conf})
          result  (q/select-neighbors edges
                                      {:relation     :depends-on
                                       :neighbor-key :kg-edge/from
                                       :id-set       #{id-a id-a-dup}
                                       :edge->row-fn row-of})]
      (is (= [{:neighbor id-caller1 :conf 0.9}
              {:neighbor id-caller2 :conf 0.8}]
             result)))))

(deftest select-neighbors-callees-shape-test
  (testing "callee pipeline: filter :depends-on, drop self-loops, project :to"
    (let [edges  [edge-dep-a->callee edge-self-loop edge-impl-a->proto]
          row-of (fn [nid conf] {:neighbor nid :conf conf})
          result (q/select-neighbors edges
                                     {:relation     :depends-on
                                      :neighbor-key :kg-edge/to
                                      :id-set       #{id-a id-a-dup}
                                      :edge->row-fn row-of})]
      ;; edge-self-loop's :to is id-a (inside set) -> dropped.
      (is (= [{:neighbor id-callee1 :conf 0.95}] result)))))

(deftest select-neighbors-empty-edges-test
  (testing "empty input produces empty output"
    (is (= []
           (q/select-neighbors []
                               {:relation     :depends-on
                                :neighbor-key :kg-edge/from
                                :id-set       #{}
                                :edge->row-fn (fn [_ _] {:never :called})})))))

;; =============================================================================
;; select-neighbors — implements shape
;; =============================================================================

(deftest select-neighbors-implements-test
  (testing "implements pipeline: filter :implements, no self-loop prune"
    (let [row-of (fn [nid conf] {:neighbor nid :conf conf})
          result (q/select-neighbors
                   [edge-impl-a->proto edge-dep-c1->a]
                   {:relation     :implements
                    :neighbor-key :kg-edge/to
                    :id-set       #{}
                    :edge->row-fn row-of})]
      (is (= [{:neighbor id-proto :conf 1.0}] result)))))
