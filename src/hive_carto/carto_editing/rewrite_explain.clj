;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.rewrite-explain
  "Zero-hit diagnostics for the rewrite DSL (CARTO-REWRITE-EXPLAIN).

   The structural matcher is silent on a miss. When a rewrite plans zero
   replacements, `explain-files` reports the NEAR-MISSES: list forms whose head
   symbol has the pattern head's name yet did not match, each with the reason:

     :arity-mismatch  the form has a different element count than the pattern
     :alias-mismatch  the head names the same var through another namespace
                      spelling (`st/x` in the pattern, `hive-test.trifecta/x`
                      in the source)
     :literal-symbol  a bare pattern symbol (matched literally) differs from
                      the form's element there; `?x` is the wildcard

   `near-misses` is pure over data; `explain-source` reads source text with
   *read-eval* off; `explain-files` is the only fn that touches the disk."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(def NearMiss
  "One near-miss of a pattern against a list form."
  [:map
   [:reason [:enum :arity-mismatch :alias-mismatch :literal-symbol]]
   [:expected :any]
   [:actual :any]
   [:position {:optional true} :int]
   [:line {:optional true} :int]])

(def reason-hints
  "What a caller should change for each near-miss reason."
  {:arity-mismatch "the pattern is positional: widen it with `_` placeholders or a `?&rest` segment"
   :alias-mismatch "the pattern head must be spelled as the source spells it (alias or full namespace)"
   :literal-symbol "a bare symbol matches literally; write `?x` to match any form there"})

(defn- capture-sym? [x]
  (and (symbol? x) (nil? (namespace x))
       (str/starts-with? (name x) "?") (> (count (name x)) 1)))

(defn- segment-sym? [x]
  (and (symbol? x)
       (or (= '_& x) (str/starts-with? (name x) "?&"))))

(defn- literal-sym? [x]
  (and (symbol? x) (not= '_ x) (not (capture-sym? x)) (not (segment-sym? x))))

(defn- literal-miss
  "First position past the head where a literal pattern symbol differs from
   the form's element, as a near-miss, or nil."
  [pattern form]
  (some (fn [[i p f]]
          (when (and (literal-sym? p) (not= p f))
            {:reason :literal-symbol :position i :expected (str p) :actual (pr-str f)}))
        (map vector (range 1 (count pattern)) (rest pattern) (rest form))))

(defn- miss
  "Why list `form`, whose head shares the pattern head's name, did not match
   `pattern`, or nil when no reason can be stated."
  [pattern form]
  (let [phead (first pattern)
        fhead (first form)
        segs  (count (filter segment-sym? pattern))
        fixed (- (count pattern) segs)
        line  (:line (meta form))]
    (some-> (cond
              (not= (namespace phead) (namespace fhead))
              {:reason :alias-mismatch :expected (str phead) :actual (str fhead)}

              (and (pos? segs) (< (count form) fixed))
              {:reason :arity-mismatch :expected (str ">=" fixed) :actual (count form)}

              (pos? segs) nil

              (not= (count pattern) (count form))
              {:reason :arity-mismatch :expected (count pattern) :actual (count form)}

              :else (literal-miss pattern form))
            (cond-> line (assoc :line line)))))

(defn near-misses
  "Every list form inside `form` (itself included) whose head symbol has the
   same name as the head of list `pattern` but cannot match it, as NearMiss
   maps in walk order. Empty when the pattern has no symbol head. Pure."
  [pattern form]
  (if-not (and (seq? pattern) (symbol? (first pattern)))
    []
    (let [pname (name (first pattern))]
      (into []
            (comp (filter #(and (seq? %) (symbol? (first %)) (= pname (name (first %)))))
                  (keep #(miss pattern %)))
            (tree-seq coll? seq form)))))

(defn- read-all
  "Top-level forms of `source`, read with *read-eval* off and line metadata.
   Reading stops at the first form the reader refuses."
  [source]
  (binding [*read-eval* false]
    (let [rdr (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. source))]
      (loop [acc []]
        (let [f (r/rescue ::stop (read {:eof ::stop :read-cond :allow} rdr))]
          (if (= ::stop f) acc (recur (conj acc f))))))))

(defn explain-source
  "Near-misses of `pattern` across the top-level forms of `source`, at most
   `limit`, each carrying the hint for its reason."
  [source pattern limit]
  (->> (read-all source)
       (mapcat #(near-misses pattern %))
       (take limit)
       (mapv #(assoc % :hint (reason-hints (:reason %))))))

(defn explain-files
  "Near-misses of `pattern` per file, at most `limit` per file, as a vector of
   {:file :near-misses}; files without one are omitted. A file that cannot be
   read is skipped."
  ([files pattern] (explain-files files pattern 5))
  ([files pattern limit]
   (into []
         (keep (fn [file]
                 (let [found (r/rescue [] (explain-source (slurp file) pattern limit))]
                   (when (seq found) {:file file :near-misses found}))))
         files)))

(m/=> near-misses [:=> [:cat :any :any] [:vector NearMiss]])
(m/=> explain-source [:=> [:cat :string :any :int] [:vector :map]])
