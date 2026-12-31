;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.purity-taint-vocab-test
  "The effect-set's tag vocabulary has ONE definition, hive-shape's
   effect-vocab. purity-taint must not carry a second, hand-written copy:
   the old `#{:clock :state :io :network}` went stale the moment the vocab
   gained :concurrency and :dynamic."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.purity-taint :as pt]
            [hive-shape.rewrite.effect-vocab :as vocab]))

(deftest effect-tags-are-the-vocab-tags
  (is (= (set (vals (vocab/effective-roots))) (set (pt/effect-tags))))
  (testing "the tiers the vocab gained are visible to the detector"
    (is (contains? (set (pt/effect-tags)) :concurrency))
    (is (contains? (set (pt/effect-tags)) :dynamic))))

(deftest concurrency-and-dynamic-roots-taint
  (is (= :concurrency (pt/effect-of-callee "clojure.core/future")))
  (is (= :concurrency (pt/effect-of-callee "clojure.core/pmap")))
  (is (= :dynamic (pt/effect-of-callee "clojure.core/requiring-resolve"))))

(deftest a-registered-tag-is-reported-without-a-code-change
  (let [scope "purity-taint-vocab-test"]
    (try
      (vocab/register! "acme.gpu/launch!" :gpu {:scope scope})
      (is (contains? (set (pt/effect-tags scope)) :gpu))
      (is (not (contains? (set (pt/effect-tags)) :gpu)))
      (finally (vocab/unregister! "acme.gpu/launch!" scope)))))

(deftest no-hand-written-tag-set-survives
  (let [desc (:description (detectors/get-detector :purity-taint))
        doc  (:doc (meta (find-ns 'hive-carto.cartography.detectors.purity-taint)))]
    (doseq [[label text] {"description" desc "ns docstring" doc}]
      (is (string? text) label)
      (is (not (str/includes? text "#{:clock :state :io :network}")) label))))
