;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.protocol-impl-gap-source-trifecta-test
  "Trifecta (golden + property + mutation) for `pick-source`, the seam that
   puts protocol-impl-gap on the single-source lever. Verbatim source wins; the index snippet is a
   fallback only when it is not elided. Pure target, zero IO."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.carto.read.definition :as defin]
            [hive-carto.cartography.detectors.protocol-impl-gap :as gap]
            [hive-carto.cartography.patterns.builtin :as builtin]))

(def ^:private proto-src
  "(defprotocol P\n  (-a [this])\n  (-b [this x]))")

(def ^:private elided
  (str "(defprotocol P\n    " defin/elision-marker "\n"))

(defn- usable-source?
  "A pick is usable when it is a non-empty string with no elision marker."
  [s]
  (and (string? s) (seq s) (not (defin/body-elided? s))))

(def ^:private gen-args
  "[verbatim snippet] with verbatim always present and the snippet always
   elided, so only an implementation that prefers verbatim stays usable."
  (gen/let [n (gen/choose 1 6)]
    (let [methods (str/join "\n" (map #(str "  (-m" % " [this])") (range n)))]
      [(str "(defprotocol P" n "\n" methods ")") elided])))

(deftrifecta pick-source-contract
  hive-carto.cartography.detectors.protocol-impl-gap/pick-source
  {:apply?        true
   :golden-path   "test/golden/detectors/protocol-impl-gap-pick-source.edn"
   :cases         {:verbatim-wins        [proto-src elided]
                   :verbatim-over-plain  [proto-src "(defprotocol Q (-q [this]))"]
                   :plain-snippet-falls  [nil "(defprotocol Q (-q [this]))"]
                   :elided-snippet-nil   [nil elided]
                   :empty-verbatim-falls ["" "(defprotocol Q (-q [this]))"]
                   :nothing              [nil nil]}
   :gen           gen-args
   :pred          usable-source?
   :property-type :pred-fn
   :num-tests     100
   :mutations
   [["snippet-first"      (fn [v s] (or s v))]
    ["no-elision-check"   (fn [v s] (if (seq v) v s))]
    ["always-nil"         (fn [_ _] nil)]]})

(deftest pick-source-is-public-seam
  (is (= proto-src (gap/pick-source proto-src elided))))

(deftest elided-content-read-rule-excludes-no-detector
  (testing "the rule no longer carves out protocol_impl_gap.clj"
    (let [rule (some #(when (= :elided-content-read (:key %)) %) builtin/builtins)]
      (is (some? rule))
      (is (empty? (:exclude-paths rule))))))
