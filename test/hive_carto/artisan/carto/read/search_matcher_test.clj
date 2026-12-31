;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.read.search-matcher-test
  "Regression lock for `ns-pattern->matcher`: regex-idiom `.*` wildcards must
   behave as match-all / contains, not require a literal leading dot. Guards
   the carto_search empty-result root cause."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.read.search :as search]))

(def ^:private match? @#'search/ns-pattern->matcher)

(def ^:private sample-nss
  ["hive-carto.cartography.repository"
   "hive-carto.artisan.carto.read.search"
   "other.lib.core"])

(defn- match-count [pattern]
  (count (filter #(boolean ((match? pattern) %)) sample-nss)))

(deftest regex-idiom-wildcards-match-all
  (testing "`.*` matches everything, same as blank and glob `*`"
    (is (= 3 (match-count ".*")))
    (is (= (match-count "") (match-count ".*") (match-count "*")))))

(deftest pattern-mode-classifiers-agree-with-the-matchers
  (testing "name-pattern-mode names the branch name-pattern->pred takes"
    (is (= [:all :regex :glob :exact]
           (mapv search/name-pattern-mode ["" "/re/" "*x*" "rerank"]))))

  (testing "ns-pattern-mode names the branch ns-pattern->matcher takes"
    (is (= [:all :glob :glob :prefix]
           (mapv search/ns-pattern-mode ["" "*x*" ".*x.*" "hive-carto.artisan"]))))

  (testing "the classifier tracks the pred: an :exact name matches only itself"
    (let [[pred tag] (@#'search/name-pattern->pred "rerank")]
      (is (= :exact (search/name-pattern-mode "rerank")))
      (is (pred "rerank"))
      (is (not (pred "rerank-hits")))
      (is (= "name:rerank" tag) "exact is the only tag-pushable mode")))

  (testing "a /regex/ name is substring-capable and pushes no tag"
    (let [[pred tag] (@#'search/name-pattern->pred "/rank/")]
      (is (= :regex (search/name-pattern-mode "/rank/")))
      (is (pred "rerank-hits"))
      (is (nil? tag))))

  (testing "a bare ns is a prefix, so a mid-name match fails"
    (let [m (@#'search/ns-pattern->matcher "cartography")]
      (is (= :prefix (search/ns-pattern-mode "cartography")))
      (is (not (m "hive-carto.cartography.repository")))
      (is ((@#'search/ns-pattern->matcher "*cartography*")
           "hive-carto.cartography.repository")))))

(deftest regex-idiom-substring
  (testing "`.*foo.*` matches by substring, same as glob `*foo*`"
    (is (= (match-count "*repositor*") (match-count ".*repositor.*")))
    (is (= 1 (match-count ".*repositor.*")))))

(deftest glob-and-prefix-semantics-unchanged
  (testing "genuine glob and prefix semantics are preserved"
    (is (= 3 (match-count "*")))
    (is (= 2 (match-count "hive-carto.*")))
    (is (= 1 (match-count "hive-carto.cartography")))
    (is (= 0 (match-count "cartography")) "bare substring is prefix-anchored, not a match")
    (is (= 0 (match-count "foo.bar")))))
