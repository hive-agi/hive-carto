;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.patterns.engine
  "carto's structural matcher as a hive-system IPatternEngine, engine-id :structural.

   :pattern/expr is one or more s-expression templates (EDN text, alternatives);
   a subject is Clojure source text. Matches are outermost, subject-ordered,
   offsets into the subject; :match/groups are the template's captures in order
   of first appearance."
  (:require [clojure.edn :as edn]
            [hive-carto.cartography.structural-search :as ss]
            [hive-dsl.result :as r]
            [hive-system.pattern.protocols :as proto]
            [hive-system.pattern.schema :as ps]
            [malli.core :as m]
            [rewrite-clj.zip :as z])
  (:import (java.io PushbackReader StringReader)))

(def supported-flags
  "Every Flag this engine honours."
  #{})

(def ^:private matcher-heads '#{?re ?pred ?contains})

(defn read-templates
  "Result<[template]> — every top-level form in EXPR, at least one."
  [expr]
  (r/try-effect* :pattern/bad-expression
                 (let [rdr (PushbackReader. (StringReader. expr))
                       eof (Object.)]
                   (loop [acc []]
                     (let [form (edn/read {:eof eof} rdr)]
                       (cond
                         (not (identical? form eof)) (recur (conj acc form))
                         (seq acc)                   acc
                         :else (throw (ex-info "empty structural expression"
                                               {:expr expr}))))))))

(defn template-captures
  "Capture keys of TEMPLATE in order of first appearance."
  [template]
  (->> (tree-seq coll? seq template)
       (filter #(and (symbol? %)
                     (not (matcher-heads %))
                     (> (count (name %)) 1)
                     (= \? (first (name %)))))
       (map ss/capture-name)
       distinct
       vec))

(defn line-starts
  "Offset of the first char of each line of SOURCE; index 0 is line 1."
  [^String source]
  (loop [i 0 acc [0]]
    (let [nl (.indexOf source "\n" (int i))]
      (if (neg? nl) acc (recur (inc nl) (conj acc (inc nl)))))))

(m/=> line-starts [:=> [:cat :string] [:vector [:int {:min 0}]]])

(defn- loc-match
  "Match map for the first of TEMPLATES matching LOC, or nil."
  [templates starts loc]
  (some (fn [t]
          (when-let [{:keys [bindings]} (r/rescue nil (ss/match-pattern t loc))]
            (let [[line col] (z/position loc)
                  text       (z/string loc)
                  start      (+ (nth starts (dec line)) (dec col))]
              {:match/text   text
               :match/start  start
               :match/end    (+ start (count text))
               :match/groups (mapv #(get bindings %) (template-captures t))})))
        templates))

(defn outermost
  "MATCHES (subject-ordered by start) with every match nested in, or
   overlapping, an earlier kept one dropped."
  [matches]
  (->> (sort-by :match/start matches)
       (reduce (fn [acc mt]
                 (if (< (:match/start mt) (or (:match/end (peek acc)) 0))
                   acc
                   (conj acc mt)))
               [])))

(m/=> outermost [:=> [:cat ps/Matches] ps/Matches])

(defn scan-source
  "Result<Matches> of TEMPLATES over SOURCE. Unparseable source is an error,
   never an empty answer."
  [templates source]
  (r/let-ok [root (r/try-effect* :pattern/unparseable-subject
                                 (z/of-string source {:track-position? true}))]
            (let [starts (line-starts source)]
              (r/ok (->> (iterate z/next root)
                         (take-while #(and % (not (z/end? %))))
                         (keep #(loc-match templates starts %))
                         outermost)))))

(defn compile-pattern
  "Result<[template]> for PATTERN. A flag is an error, never a silent drop."
  [{:pattern/keys [expr flags] :as pattern}]
  (if-let [unsupported (seq (remove supported-flags (or flags #{})))]
    (r/err :pattern/unsupported-flag
           {:engine :structural :flags (vec unsupported) :pattern pattern})
    (read-templates expr)))

;; IPatternEngine is EXTENDED onto a field-less record, never implemented
;; inline. hive-system ships protocols.cljc as SOURCE: an inline
;; implementation AOT-compiles StructuralEngine against the protocol's
;; generated interface, a class that exists only in the DynamicClassLoader of
;; whichever load defined it. The published class would then name an
;; interface the linking loader cannot find, and a protocol reload during the
;; release compile leaves the class implementing a stale interface
;; (`No implementation of method: :engine-id`). `extend` registers the
;; methods on the protocol var at load time, so the class names no interface.
(defrecord StructuralEngine [])

(extend StructuralEngine
  proto/IPatternEngine
  {:engine-id (fn [_] :structural)
   :match?    (fn [_ pattern subject]
                (r/let-ok [templates (compile-pattern pattern)
                           matches   (scan-source templates subject)]
                          (r/ok (boolean (seq matches)))))
   :scan      (fn [_ pattern subject]
                (r/let-ok [templates (compile-pattern pattern)]
                          (scan-source templates subject)))})

(defn make-engine
  "A stateless structural engine."
  []
  (->StructuralEngine))
