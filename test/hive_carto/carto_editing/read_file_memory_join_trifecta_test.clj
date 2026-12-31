;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.read-file-memory-join-trifecta-test
  "Memory :applies-to edges hold project-relative paths, carto holds absolute
   ones. These lock the pure join that
   read-file uses to surface memories by file path."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.carto-editing.read-file :as rf]))

(def ^:private abs "/w/proj/src/a/b.clj")

(defn match-against-fixture
  "Arity-1 subject for the trifecta: does `rel` name the fixture file?"
  [rel]
  (rf/path-suffix-match? abs rel))

(def ^:private seg-gen
  (gen/elements ["src" "a" "b.clj" "xa" "proj" "w" "test" "c.clj"]))

(def ^:private rel-gen
  (gen/fmap #(str/join "/" %) (gen/vector seg-gen 1 5)))

(deftrifecta path-suffix-match
  hive-carto.carto-editing.read-file-memory-join-trifecta-test/match-against-fixture
  {:golden-path "test/golden/carto-editing/memory-join-suffix.edn"
   :cases {:relative-tail   "src/a/b.clj"
           :longer-tail     "proj/src/a/b.clj"
           :absolute        "/w/proj/src/a/b.clj"
           :bare-name       "b.clj"
           :partial-segment "a/xb.clj"
           :sibling-dir     "src/xa/b.clj"
           :other-absolute  "/other/src/a/b.clj"
           :blank           ""}
   :gen rel-gen
   :pred (fn [out] (boolean? out))
   :num-tests 200
   :mutations [["plain-ends-with" (fn [rel] (str/ends-with? abs rel))]
               ["always-true"     (fn [_] true)]]})

(deftest path-tails-are-the-lookup-keys
  (testing "every tail of two or more segments, longest first, no bare name"
    (is (= ["w/proj/src/a/b.clj" "proj/src/a/b.clj" "src/a/b.clj" "a/b.clj"]
           (rf/path-tails abs)))
    (is (= [] (rf/path-tails nil)))
    (is (= [] (rf/path-tails "/b.clj"))))
  (testing "each tail is accepted by the matcher (lookup and check agree)"
    (is (every? #(rf/path-suffix-match? abs %) (rf/path-tails abs)))))

(deftest file-memory-ids-join
  (testing "rows naming another file, or a sibling directory, are dropped"
    (is (= ["m1" "m3"]
           (rf/file-memory-ids abs [["m1" "src/a/b.clj"]
                                    ["m2" "src/xa/b.clj"]
                                    ["m1" abs]
                                    ["m3" "proj/src/a/b.clj"]
                                    ["m4" "b.clj"]])))))

(deftest merge-memory-candidates-order-and-cap
  (is (= ["e1" "e2" "f1"] (rf/merge-memory-candidates ["e1" "e2"] ["e2" "f1" "f2"] 3)))
  (is (= [] (rf/merge-memory-candidates ["e1"] ["f1"] 0))))
