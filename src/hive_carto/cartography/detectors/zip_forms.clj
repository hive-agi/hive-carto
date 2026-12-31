;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.zip-forms
  "Detector-side zipper vocabulary over Clojure source: nesting forms and defn
   arglists."
  (:require [hive-carto.artisan.action-algebra.defn-form :as defn-form]
            [hive-carto.artisan.action-algebra.zip :refer [head-sym]]
            [rewrite-clj.zip :as z]))

(def nesting-heads
  "Heads of control-flow and binding forms that open a nesting level."
  '#{if if-not if-let if-some
     when when-not when-let when-some when-first
     cond condp case let letfn loop doseq for
     try binding with-open with-redefs with-local-vars fn fn*})

(defn nests?
  "True when `loc` opens a nesting level: a `nesting-heads` form or a `#()`
   fn literal."
  [loc]
  (or (= :fn (z/tag loc))
      (contains? nesting-heads (head-sym loc))))

(defn arglist-locs
  "Every arglist vector of the defn `defn-loc`, metadata unwrapped, in source
   order."
  [defn-loc]
  (map :arglist (defn-form/arities defn-loc)))
