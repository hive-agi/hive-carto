;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.extract-edge-migration-test
  "Contract for extract-namespace's SELF-DECLARED edge migration.

   Moving a form does not change what it calls — it changes the namespace the
   call is attributed to. Every such edge is a relabel of an edge that already
   existed, and the op knows all of them. Declaring them is what keeps the iso
   gate meaningful (a genuinely new edge is exactly what is left over) and
   usable (the caller stops transcribing ~19 mechanical consequences per
   extracted cluster).

   Mirrors rename-symbol's `rename-edge-migration`, which landed the same
   treatment for renames."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.callees :as callees]
            [hive-carto.artisan.carto.read.verify-iso :as verify-iso]
            [hive-carto.cartography.handlers.composites :as composites]))

(def ^:private migration #'composites/extract-edge-migration)
(def ^:private reexports #'composites/extract-alias-reexports)
(def ^:private orphan-set #'verify-iso/allowed-orphan-set)
(def ^:private classify #'verify-iso/classify-faults)

;; The measured shipping cluster from the card, reduced to its four classes.
(def ^:private cluster
  ["acme.orders.pipeline/shipping-cents"
   "acme.orders.pipeline/base-rate-cents"
   "acme.orders.pipeline/zone"
   "acme.orders.pipeline/eta-days"
   "acme.orders.pipeline/weight-surcharge-cents"])

(def ^:private stored-callees
  {"acme.orders.pipeline/shipping-cents"          ["acme.orders.pipeline/base-rate-cents"]
   "acme.orders.pipeline/zone"                    ["clojure.core/let"]
   "acme.orders.pipeline/eta-days"                ["clojure.core/case"]
   "acme.orders.pipeline/weight-surcharge-cents"  ["acme.orders.util/total-weight"]
   "acme.orders.pipeline/base-rate-cents"         []})

(defn- edges-for
  ([alias-mode] (edges-for alias-mode stored-callees))
  ([alias-mode callee-map]
   (with-redefs [callees/batch-call-edges-by-qn (fn [_] {:qn->callees callee-map})]
     (migration cluster "acme.orders.shipping" alias-mode "demo"))))

(defn- pair-set [edges] (into #{} (map (juxt :from :to)) edges))

;; ---------------------------------------------------------------------------
;; The four classes the card measured
;; ---------------------------------------------------------------------------

(deftest relabels-a-moved-forms-pre-existing-core-call
  (testing "class 3 — the form is unchanged, only its ns attribution moved"
    (let [pairs (pair-set (edges-for :none))]
      (is (contains? pairs ["acme.orders.shipping/zone" "clojure.core/let"]))
      (is (contains? pairs ["acme.orders.shipping/eta-days" "clojure.core/case"])))))

(deftest relabels-a-moved-forms-pre-existing-outbound-call
  (testing "class 4 — relabelled caller, identical callee"
    (is (contains? (pair-set (edges-for :none))
                   ["acme.orders.shipping/weight-surcharge-cents"
                    "acme.orders.util/total-weight"]))))

(deftest relabels-both-ends-inside-the-cluster
  (testing "class 1 — an edge between two moved forms lands in the target ns"
    (let [pairs (pair-set (edges-for :none))]
      (is (contains? pairs ["acme.orders.shipping/shipping-cents"
                            "acme.orders.shipping/base-rate-cents"])
          "both ends relabelled")
      (is (contains? pairs ["acme.orders.shipping/shipping-cents"
                            "acme.orders.pipeline/base-rate-cents"])
          "and the alias-resolved form, which is what the index may record"))))

(deftest declares-its-own-alias-defs
  (testing "class 2 — :alias-mode :def-private mints old-ns -> target-ns"
    (let [pairs (pair-set (edges-for :def-private))]
      (is (contains? pairs ["acme.orders.pipeline/zone"
                            "acme.orders.shipping/zone"]))
      (is (= (count cluster)
             (count (filter (fn [[from _]] (some #{from} cluster)) pairs)))
          "one alias edge per moved form")))

  (testing ":alias-mode :none mints none"
    (is (empty? (filter (fn [[from _]] (some #{from} cluster))
                        (pair-set (edges-for :none)))))))

;; ---------------------------------------------------------------------------
;; Shape + boundaries
;; ---------------------------------------------------------------------------

(deftest migration-is-sorted-and-distinct
  (let [edges (edges-for :def-private)]
    (is (= edges (distinct edges)))
    (is (= edges (sort-by (juxt :from :to) edges)))
    (is (every? #(and (string? (:from %)) (string? (:to %))) edges))))

(deftest a-form-with-no-stored-callees-contributes-only-its-alias
  (let [pairs (pair-set (edges-for :def-private {"acme.orders.pipeline/zone" []}))]
    (is (contains? pairs ["acme.orders.pipeline/zone" "acme.orders.shipping/zone"]))
    (is (not-any? (fn [[from _]] (= "acme.orders.shipping/zone" from)) pairs))))

(deftest an-unqualified-source-name-is-skipped-not-guessed
  (testing "a name with no ns half cannot be relabelled, so it declares nothing"
    (with-redefs [callees/batch-call-edges-by-qn (fn [_] {:qn->callees {}})]
      (is (empty? (migration ["bare-name"] "acme.orders.shipping" :none "demo"))))))

;; ---------------------------------------------------------------------------
;; The re-export waiver
;; ---------------------------------------------------------------------------

(deftest reexports-are-declared-only-when-minted
  (is (= (vec (sort cluster)) (reexports cluster :def-private)))
  (is (nil? (reexports cluster :none))))

(deftest allowed-orphan-set-normalizes-both-shapes
  (is (= #{"a/one" "b/two"} (orphan-set ["a/one" {:qn "b/two"}])))
  (is (= #{} (orphan-set [nil "" {:qn nil} {}])))
  (is (= #{} (orphan-set nil))))

(deftest a-declared-reexport-is-not-a-fault
  (testing "the alias the op minted is waived; an undeclared orphan still fails"
    (let [pre   #{["caller/f" "old.ns/moved"] ["caller/f" "old.ns/other"]}
          ;; both re-export points survive, neither is called any more
          post  #{["old.ns/moved" "new.ns/moved"] ["old.ns/other" "new.ns/other"]}
          faults (fn [waived]
                   (with-redefs [verify-iso/broken-edges       (fn [_ _] [])
                                 verify-iso/missing-requires   (fn [_ _] [])]
                     (:orphans (classify pre post "demo" #{} #{} waived))))]
      (is (= #{"old.ns/moved" "old.ns/other"}
             (set (map :qn (faults #{}))))
          "undeclared: both reported")
      (is (= #{"old.ns/other"}
             (set (map :qn (faults #{"old.ns/moved"}))))
          "declared: only the undeclared one survives")
      (is (empty? (faults #{"old.ns/moved" "old.ns/other"}))))))

(deftest classify-faults-5-arity-waives-nothing
  (testing "the old arity keeps its exact behaviour"
    (let [pre  #{["caller/f" "old.ns/moved"]}
          post #{["old.ns/moved" "new.ns/moved"]}]
      (with-redefs [verify-iso/broken-edges     (fn [_ _] [])
                    verify-iso/missing-requires (fn [_ _] [])]
        (is (= ["old.ns/moved"]
               (mapv :qn (:orphans (classify pre post "demo" #{} #{})))))))))
