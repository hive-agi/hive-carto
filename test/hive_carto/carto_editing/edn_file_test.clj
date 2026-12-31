;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.edn-file-test
  "Coverage for the comment/format-preserving .edn read + edit primitives
   (card 20260718200024 — carto had no .edn edit path)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-carto.carto-editing.edn-file :as ef]))

(def ^:private sample
  "{:deps {foo/bar {:mvn/version \"1.0\"}} ;; keep me\n :aliases {:test {:extra-paths [\"test\"]}}}")

(deftest read-region-slices-or-passes-through
  (testing "nil region -> whole text"
    (is (= sample (ef/read-region sample nil))))
  (testing "1-based inclusive region"
    (is (= "b\nc" (ef/read-region "a\nb\nc\nd" [2 3])))
    (is (= "a" (ef/read-region "a\nb\nc" [1 1]))))
  (testing "out-of-range clamps to file bounds"
    (is (= "b\nc" (ef/read-region "a\nb\nc" [2 99])))))

(deftest parse-key-path-reads-edn-segments
  (is (= [:aliases :test 'foo/bar 0]
         (:path (ef/parse-key-path [":aliases" ":test" "foo/bar" "0"]))))
  (testing "non-string segments pass through"
    (is (= [:a :b] (:path (ef/parse-key-path [:a :b]))))))

(deftest get-in-edn-reads-nested-value
  (is (= {:mvn/version "1.0"}
         (:value (ef/get-in-edn sample [":deps" "foo/bar"]))))
  (testing "empty path -> whole parsed value"
    (is (= (edn/read-string sample) (:value (ef/get-in-edn sample [])))))
  (testing "unreadable edn -> error"
    (is (:error (ef/get-in-edn "{:a :b" [":a"])))))

(deftest assoc-in-edn-preserves-comments-and-creates-paths
  (testing "adds a nested dep, comment survives"
    (let [{:keys [text]} (ef/assoc-in-edn sample [":deps" "new/dep"] "{:mvn/version \"3.3\"}")]
      (is (str/includes? text ";; keep me"))
      (is (str/includes? text "new/dep {:mvn/version \"3.3\"}"))
      ;; round-trips to the intended data
      (is (= {:mvn/version "3.3"} (get-in (edn/read-string text) [:deps 'new/dep])))))
  (testing "creates intermediate maps"
    (let [{:keys [text]} (ef/assoc-in-edn sample [":aliases" ":test" ":extra-deps" "baz/qux"]
                                          "{:mvn/version \"2.0\"}")]
      (is (= {:mvn/version "2.0"}
             (get-in (edn/read-string text) [:aliases :test :extra-deps 'baz/qux])))))
  (testing "guards"
    (is (:error (ef/assoc-in-edn sample [] "1")))
    (is (:error (ef/assoc-in-edn sample [":a"] "")))))

(deftest assoc-in-edn-reindents-multiline-values
  (let [src   "{:aliases\n {:test {:extra-paths [\"test\"]\n         :extra-deps {a/b {:mvn/version \"1\"}}}}}"
        val   "{a/b\n {:mvn/version \"1\"}\n c/d\n {:mvn/version \"2\"}}"
        {:keys [text]} (ef/assoc-in-edn src [":aliases" ":test" ":extra-deps"] val)
        lines (vec (str/split-lines text))
        open  (first (keep-indexed (fn [i l] (when (str/includes? l ":extra-deps {") i)) lines))
        col   (str/index-of (nth lines open) "{a/b")
        lead  (fn [l] (count (take-while #{\space} l)))]
    (testing "the value's first line lands at the destination column"
      (is (= 21 col)))
    (testing "continuation lines are padded to the destination column, keeping relative indent"
      (is (= (mapv #(+ col (lead %)) (rest (str/split-lines val)))
             (mapv lead (subvec lines (inc open) (+ open 4))))))
    (testing "the spliced value still reads back as the intended data"
      (is (= (edn/read-string val)
             (get-in (edn/read-string text) [:aliases :test :extra-deps]))))))

(deftest assoc-in-edn-never-shifts-inside-string-literals
  (testing "a multi-line string literal is spliced verbatim rather than re-indented"
    (let [src "{:aliases\n {:test {:extra-paths [\"test\"]\n         :extra-deps {a/b {:mvn/version \"1\"}}}}}"
          val "{:doc \"one\ntwo\"}"
          {:keys [text]} (ef/assoc-in-edn src [":aliases" ":test" ":extra-deps"] val)]
      (is (= (edn/read-string val)
             (get-in (edn/read-string text) [:aliases :test :extra-deps])))
      (is (str/includes? text "\ntwo\""))))
  (testing "single-line values are unaffected by the reindent path"
    (let [src "{:deps {foo/bar {:mvn/version \"1.0\"}} ;; keep me\n :aliases {:test {:extra-paths [\"test\"]}}}"
          {:keys [text]} (ef/assoc-in-edn src [":deps" "new/dep"] "{:mvn/version \"3.3\"}")]
      (is (= (str "{:deps {foo/bar {:mvn/version \"1.0\"}\n"
                  "        new/dep {:mvn/version \"3.3\"}} ;; keep me\n"
                  " :aliases {:test {:extra-paths [\"test\"]}}}")
             text)))))

(deftest dissoc-in-edn-removes-and-preserves-siblings
  (testing "removes a top-level key"
    (let [{:keys [text]} (ef/dissoc-in-edn sample [":aliases"])]
      (is (not (contains? (edn/read-string text) :aliases)))
      (is (contains? (edn/read-string text) :deps))))
  (testing "removes a nested key, comment survives"
    (let [src "{:deps {foo/bar {:mvn/version \"1.0\"} baz/qux {:mvn/version \"2.0\"}} ;; c\n}"
          {:keys [text]} (ef/dissoc-in-edn src [":deps" "baz/qux"])]
      (is (str/includes? text ";; c"))
      (is (= #{'foo/bar} (set (keys (:deps (edn/read-string text))))))))
  (testing "empty path guard"
    (is (:error (ef/dissoc-in-edn sample [])))))
