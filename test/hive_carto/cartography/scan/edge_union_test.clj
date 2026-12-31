;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.edge-union-test
  "Contract for unioning a second provider's call edges into the first's.

   clojure-lsp attributes a usage to the var that encloses it and DROPS a usage
   it cannot attribute, so a call inside a defmethod body reaches a full scan
   only through the macroexpand overlay - confidence 0.85, and only for a
   namespace already loaded in the scanning JVM. clj-kondo plus outline-span
   attribution produces the same edge statically. The union lets a full scan
   keep clojure-lsp's var-defs while recovering the bodies it cannot see.

   The load-bearing property is that the union is ADDITIVE: a full scan run
   after an incremental sync must never downgrade or drop an edge the sync
   established."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.scan.edge :as edge]))

(defn- e
  "One call edge. `col` varies independently of identity on purpose - see
   `a-column-is-not-part-of-the-call-site`."
  ([caller callee file line] (e caller callee file line 1 nil))
  ([caller callee file line col] (e caller callee file line col nil))
  ([caller callee file line col src]
   (cond-> {:caller-ns "acme.core" :caller-fn caller
            :callee-ns "acme.dep"  :callee-fn callee
            :file file :line line :col col}
     src (assoc :source-type src))))

;; The test's own notion of a call site. It MIRRORS the production key
;; (edge/call-site-key is private) minus nothing - the column is excluded there
;; too, which `a-column-is-not-part-of-the-call-site` pins. If production ever
;; starts counting the column, that example fails and this oracle is wrong.
(defn- site [x] ((juxt :caller-ns :caller-fn :callee-ns :callee-fn :file :line) x))

;; ---------------------------------------------------------------------------
;; Example
;; ---------------------------------------------------------------------------

(deftest an-edge-the-base-lacks-is-added
  (let [base  [(e "f" "g" "a.clj" 10)]
        extra [(e "qa-facet::qa/trifecta" "build" "a.clj" 25)]
        u     (edge/union-call-graph base extra)]
    (is (= 2 (count u)))
    (is (= "qa-facet::qa/trifecta" (:caller-fn (second u)))
        "the defmethod-body edge clojure-lsp could not attribute")))

(deftest the-base-wins-a-collision-so-nothing-is-reclassified
  (let [base  [(e "f" "g" "a.clj" 10 3 :automated)]
        extra [(e "f" "g" "a.clj" 10 3 :macroexpanded)]
        u     (edge/union-call-graph base extra)]
    (is (= 1 (count u)))
    (is (= :automated (:source-type (first u)))
        "a full scan must not downgrade an edge an incremental sync established")))

(deftest a-column-is-not-part-of-the-call-site
  (testing "the LSP sidecar supplies no column and kondo supplies one per
            occurrence, so counting it would make every cross-provider pair
            look distinct and DOUBLE the graph instead of unioning it"
    (is (= 1 (count (edge/union-call-graph [(e "f" "g" "a.clj" 10 3)]
                                           [(e "f" "g" "a.clj" 10 47)]))))))

(deftest two-calls-on-different-lines-are-two-occurrences
  (is (= 2 (count (edge/union-call-graph [(e "f" "g" "a.clj" 10)]
                                         [(e "f" "g" "a.clj" 12)])))))

(deftest base-order-is-preserved
  (let [base [(e "a" "x" "a.clj" 1) (e "b" "x" "a.clj" 2) (e "c" "x" "a.clj" 3)]]
    (is (= ["a" "b" "c"] (mapv :caller-fn (edge/union-call-graph base []))))))

(deftest a-repeat-inside-extra-is-collapsed
  (is (= 1 (count (edge/union-call-graph [] [(e "f" "g" "a.clj" 10)
                                             (e "f" "g" "a.clj" 10)])))))

(deftest empty-inputs-are-total
  (is (= [] (edge/union-call-graph [] [])))
  (is (= [] (edge/union-call-graph nil nil)))
  (is (= 1 (count (edge/union-call-graph [] [(e "f" "g" "a.clj" 1)]))))
  (is (= 1 (count (edge/union-call-graph [(e "f" "g" "a.clj" 1)] [])))))

(deftest a-symbol-and-its-name-are-the-same-call-site
  (testing "providers disagree on symbol-vs-string; identity must not"
    (is (= 1 (count (edge/union-call-graph
                     [{:caller-ns 'acme.core :caller-fn 'f
                       :callee-ns 'acme.dep :callee-fn 'g
                       :file "a.clj" :line 1}]
                     [(e "f" "g" "a.clj" 1)]))))))

(deftest an-unkeyable-edge-is-kept-and-never-collapsed
  (testing "a missing line means UNKNOWN identity - two such edges must not be
            silently merged into one"
    (let [bad [{:caller-ns "a" :caller-fn "f" :callee-ns "b" :callee-fn "g"
                :file "a.clj"}
               {:caller-ns "a" :caller-fn "f" :callee-ns "b" :callee-fn "g"
                :file "a.clj"}]]
      (is (= 2 (count (edge/union-call-graph [] bad)))))))

;; ---------------------------------------------------------------------------
;; Property
;; ---------------------------------------------------------------------------

(def ^:private gen-edge
  (gen/fmap (fn [[caller callee line col]]
              (e (str "f" caller) (str "g" callee) "a.clj" line col))
            (gen/tuple (gen/choose 0 4) (gen/choose 0 4)
                       (gen/choose 1 40) (gen/choose 1 8))))

(def ^:private gen-graph (gen/vector gen-edge 0 25))

(defspec the-union-never-loses-a-base-edge 200
  (prop/for-all [base gen-graph extra gen-graph]
    (let [u (edge/union-call-graph base extra)]
      (= base (take (count base) u)))))

(defspec the-union-only-grows 200
  (prop/for-all [base gen-graph extra gen-graph]
    (>= (count (edge/union-call-graph base extra)) (count base))))

(defspec the-union-carries-every-distinct-call-site-of-both 200
  (prop/for-all [base gen-graph extra gen-graph]
    (= (into (set (map site base)) (map site) extra)
       (set (map site (edge/union-call-graph base extra))))))

(defspec the-union-introduces-no-new-duplicate-call-site 200
  ;; NOT "the result has no duplicates" — that property is false by design, and
  ;; the generator found it: `base` is passed through VERBATIM, duplicates and
  ;; all, because base-wins-and-preserve-order is what stops a full scan
  ;; dropping an edge an incremental sync established. What must hold is that
  ;; the union adds none of its own.
  (prop/for-all [base gen-graph extra gen-graph]
    (let [dup-count (fn [xs] (- (count xs) (count (set (map site xs)))))]
      (= (dup-count base)
         (dup-count (edge/union-call-graph base extra))))))

(defspec unioning-with-itself-adds-nothing 200
  (prop/for-all [g gen-graph]
    (= (edge/union-call-graph g []) (edge/union-call-graph g g))))

(defspec the-union-is-total 200
  (prop/for-all [base gen-graph extra gen-graph]
    (vector? (edge/union-call-graph base extra))))

;; ---------------------------------------------------------------------------
;; Non-vacuity control
;; ---------------------------------------------------------------------------

(deftest the-union-actually-discriminates
  (testing "POSITIVE - a genuinely new call site IS added"
    (is (= 2 (count (edge/union-call-graph [(e "f" "g" "a.clj" 1)]
                                           [(e "f" "g" "a.clj" 2)])))))
  (testing "NEGATIVE - an identical call site is NOT added"
    (is (= 1 (count (edge/union-call-graph [(e "f" "g" "a.clj" 1)]
                                           [(e "f" "g" "a.clj" 1)])))))
  (testing "so neither always-add nor always-skip satisfies both"
    (is (not= (count (edge/union-call-graph [(e "f" "g" "a.clj" 1)]
                                            [(e "f" "g" "a.clj" 2)]))
              (count (edge/union-call-graph [(e "f" "g" "a.clj" 1)]
                                            [(e "f" "g" "a.clj" 1)]))))))
