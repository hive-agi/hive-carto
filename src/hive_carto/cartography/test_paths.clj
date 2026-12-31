;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.test-paths
  "Pure source/test naming convention. Paths preserve the source extension and
   any absolute project prefix; callers decide whether a target exists."
  (:require [clojure.string :as str]))

(defn src-ns->test-ns
  "Append -test to a source namespace."
  [source-ns]
  (symbol (str source-ns "-test")))

(defn test-ns->src-ns
  "Remove the terminal -test suffix, refusing an unrelated namespace."
  [test-ns]
  (let [s (str test-ns)]
    (when-not (and (str/ends-with? s "-test") (> (count s) 5))
      (throw (ex-info "Expected a -test namespace" {:namespace test-ns})))
    (symbol (subs s 0 (- (count s) 5)))))

(defn- split-path
  [path root suffix]
  (let [parts (str/split (str path) #"/")
        i     (last (keep-indexed (fn [idx part] (when (= part root) idx)) parts))
        leaf  (last parts)]
    (when-not (and i (< i (dec (count parts)))
                   (some #(str/ends-with? leaf %) suffix))
      (throw (ex-info "Path does not match source/test layout"
                      {:path path :root root :suffix suffix})))
    [parts i leaf]))

(defn src-path->test-path
  "Map src/.../foo_bar.clj[c|s] to test/.../foo_bar_test.clj[c|s]."
  [path]
  (let [[parts i leaf] (split-path path "src" [".clj" ".cljc" ".cljs"])
        dot          (str/last-index-of leaf ".")]
    (str/join "/" (assoc (vec parts) i "test"
                         (dec (count parts))
                         (str (subs leaf 0 dot) "_test" (subs leaf dot))))))

(defn test-path->src-path
  "Inverse of src-path->test-path for matching test roots."
  [path]
  (let [[parts i leaf] (split-path path "test" [".clj" ".cljc" ".cljs"])
        dot          (str/last-index-of leaf ".")
        stem         (subs leaf 0 dot)]
    (when-not (str/ends-with? stem "_test")
      (throw (ex-info "Expected a _test filename" {:path path})))
    (str/join "/" (assoc (vec parts) i "src"
                         (dec (count parts))
                         (str (subs stem 0 (- (count stem) 5)) (subs leaf dot))))))
