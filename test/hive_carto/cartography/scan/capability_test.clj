;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.capability-test
  "The scan capability stamp. Pure — no store, no scan."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.capability :as sut]
            [clojure.string :as str]
            [hive-carto.cartography.scan.collectors :as collectors]))

(deftest a-stamp-is-read-from-the-stored-result
  (testing "the stamp is whatever the result recorded, as a set"
    (is (= #{:call-edges} (sut/stamp-of {:edge-classes [:call-edges]})))
    (is (= sut/current (sut/stamp-of {:edge-classes sut/current}))))
  (testing "a result carrying NO stamp is an OBSERVED empty one — it was
            written by a scanner from before stamping existed"
    (is (= #{} (sut/stamp-of {:snippets 12 :call-edges 40}))))
  (testing "no result at all is UNKNOWN, which is not an observation"
    (is (nil? (sut/stamp-of nil)))
    (is (nil? (sut/stamp-of "not a result")))))

(deftest unknown-never-buys-a-full-scan
  ;; The asymmetry is deliberate: a needless full scan on every unreadable
  ;; probe would be a self-inflicted outage across every scope.
  (is (= #{} (sut/missing nil)))
  (is (false? (sut/behind? nil))))

(deftest behind-is-falsified-by-the-scan-it-triggers
  ;; THE property that makes this safe to wire into routing. An escalation
  ;; predicate that survives its own remedy is an infinite loop, not a repair.
  (testing "a stamp from before stamping is behind"
    (is (true? (sut/behind? #{})))
    (is (= (vec (sort sut/current)) (vec (sort (sut/missing #{}))))))
  (testing "a partial stamp is behind, and names only what it lacks"
    (is (true? (sut/behind? #{:call-edges})))
    (is (not (contains? (sut/missing #{:call-edges}) :call-edges))))
  (testing "the stamp a CURRENT scan writes is not behind — so the next
            classify does not escalate again"
    (is (false? (sut/behind? sut/current)))
    (is (= #{} (sut/missing sut/current))))
  (testing "a stamp claiming MORE than this scanner mints is not behind — a
            downgrade must not trigger an endless re-scan either"
    (is (false? (sut/behind? (conj sut/current :some-future-class))))))

(deftest the-current-set-is-a-single-definition
  (testing "non-empty, and every member a keyword — a stamp of strings would
            never match and would escalate forever"
    (is (seq sut/current))
    (is (every? keyword? sut/current)))
  (testing "the satellite class is present: its absence is what this whole
            mechanism exists to detect"
    (is (contains? sut/current :schema-edges)))
  (testing "the hiccup render class is present. The write phase minted it from
            the day it existed and no stamp declared it, so a scope indexed
            without the render pass would never have escalated — :schema-edges'
            own bug, reproduced for a second class and found only by auditing
            the passes one at a time"
    (is (contains? sut/current :render-edges))))

(deftest every-collector-the-scan-builds-is-a-declared-family
  (testing "the registry's :dep keys are EXACTLY the collectors
            build-collectors hands the write phase.

            This is the seam the derivation cannot close by itself: the write
            phase now walks `families`, so it can no longer run an undeclared
            family — but a NEW pass added to build-collectors and not declared
            here would simply never be run, which is the same silent gap read
            from the other side. Equality in both directions is the assertion."
    (let [built   (collectors/build-collectors
                   {:call-graph     nil
                    :var-defs       nil
                    :file-ns        {}
                    :fs-walked-fns  nil
                    :edn-trees-data nil
                    :collect-call   (fn [_ _] [])
                    :collect-proto  (fn [_ _] [])
                    :collect-edn    (fn [_ _] [])})
          fn-keys (into #{} (filter #(str/ends-with? (name %) "-fn")) (keys built))]
      (is (= fn-keys (into #{} (map :dep) sut/families)))))
  (testing "every family names a class and a collector key, both keywords —
            the write phase looks both up by keyword and a string would
            silently resolve to nil"
    (is (seq sut/families))
    (is (every? (fn [{:keys [family dep]}] (and (keyword? family) (keyword? dep)))
                sut/families))))
