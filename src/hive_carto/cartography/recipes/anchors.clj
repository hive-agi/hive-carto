;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.anchors
  "Certificate anchors for scan-recipe hits. A scan hit is line/col anchored
   ({:file :line ...}); a certificate anchor is a qualified-name string. This
   ns maps each hit to the qn of the top-level form whose line range holds it.

   Layers: `FormIndex` is the port (file -> top-level form ranges),
   `hits->anchors` is pure over that port, `source-form-index` is the adapter
   that parses the file from disk."
  (:require [hive-dsl.result :as r]
            [rewrite-clj.zip :as z]))

(defprotocol FormIndex
  "Port: the top-level form ranges of a source file."
  (form-ranges [this file]
    "Seq of {:qn str :line int :end-line int} (1-based, inclusive) for the
     named top-level forms of `file`; empty when it cannot be read."))

(defn- range-of
  "The range in `ranges` whose [:line :end-line] holds `line`, or nil."
  [ranges line]
  (some (fn [{start :line end :end-line :as rng}]
          (when (and start end (<= start line end)) rng))
        ranges))

(defn hits->anchors
  "The set of qns of the top-level forms holding `hits`. Each hit needs :file
   and :line; a hit lacking either, or sitting between forms, adds nothing.
   Reads each distinct file through `form-index` once. Pure over the port."
  [form-index hits]
  (let [files  (into #{} (keep :file) hits)
        ranges (into {} (map (fn [f] [f (form-ranges form-index f)])) files)]
    (into #{}
          (keep (fn [{:keys [file line]}]
                  (when (and file (integer? line))
                    (:qn (range-of (get ranges file) line)))))
          hits)))

(defn- head-and-name
  "[head-sym name-sym] of a top-level list form, either nil when absent."
  [zloc]
  (let [head-loc (z/down zloc)
        head     (some-> head-loc z/sexpr)
        nm       (some-> head-loc z/right z/sexpr)]
    [(when (symbol? head) head) (when (symbol? nm) nm)]))

(defn source-ranges
  "Top-level form ranges of Clojure `source`. The ns form is named `ns`, as
   the carto index names it; other forms by their second element. Unnamed
   forms, and every form of a source without an ns form, are omitted. Throws
   on unparseable source."
  [source]
  (let [forms   (->> (iterate z/right (z/of-string source {:track-position? true}))
                     (take-while some?)
                     (filter #(= :list (z/tag %))))
        ns-name (some (fn [zloc]
                        (let [[head nm] (head-and-name zloc)]
                          (when (and (= 'ns head) nm) (str nm))))
                      forms)]
    (if-not ns-name
      []
      (into []
            (keep (fn [zloc]
                    (let [[head nm]      (head-and-name zloc)
                          [[l _] [el _]] (z/position-span zloc)
                          short          (cond (= 'ns head) "ns"
                                               nm           (name nm))]
                      (when short
                        {:qn (str ns-name "/" short) :line l :end-line el}))))
            forms))))

(defrecord SourceFormIndex []
  FormIndex
  (form-ranges [_ file]
    (r/rescue [] (source-ranges (slurp file)))))

(defn source-form-index
  "The disk-backed `FormIndex`: parses each file it is asked about."
  []
  (->SourceFormIndex))
