;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.kernel.libspec
  "Fast libspec rendering with the exact contract of
   hive-shape.emit.ns-spec/spec->str.

   spec->str renders through cljfmt on every call (~90 us per [ns :as a],
   ~680 us for a bare [ns]; measured 2026-10-23 on hive-shape 0.5.225 with
   criterium quick-bench). For the common shapes, where every token is a plain
   symbol and the vector fits on one line, the cljfmt pass is the identity, so
   `spec->str` here builds the string directly (~0.3 us). Anything outside
   that set (delimiters, whitespace, reader-significant chars, odd :refer
   values, over-wide vectors) falls back to the hive-shape implementation, so
   the output is byte-equal to ns-spec/spec->str for EVERY input. The
   generative test in kernel.libspec-trifecta-test checks this.

   an earlier bug report."
  (:require [clojure.string :as str]
            [hive-shape.emit.ns-spec :as ns-spec]
            [malli.core :as m]))

(def ^:private max-single-line
  "Widest libspec hive-shape's render-form keeps on one line (measured:
   80 chars stays flat, 81 wraps a multi-element vector)."
  80)

(def ^:private plain-sym-re
  "A token that prints as itself and that cljfmt leaves alone: a symbol body
   with no reader-significant or whitespace characters, not starting with a
   digit, colon, or reader-macro character."
  #"[a-zA-Z*+!_?<>=\-][a-zA-Z0-9*+!_?<>=\-.'/]*")

(defn- plain?
  [x]
  (and (or (string? x) (symbol? x))
       (let [s (str x)]
         (and (re-matches plain-sym-re s)
              (not (str/ends-with? s "/"))
              (not (str/includes? s "//"))
              (not (#{"nil" "true" "false"} s))))))

(defn- fast-shape?
  [{:keys [ns as refer]}]
  (and (plain? ns)
       (or (nil? as) (plain? as))
       (or (nil? refer)
           (= :all refer)
           (and (sequential? refer) (every? plain? refer)))))

(defn- fast-render
  [{:keys [ns as refer]}]
  (cond-> (str "[" ns)
    as             (str " :as " as)
    (= :all refer) (str " :refer :all")
    (and (sequential? refer) (seq refer))
    (str " :refer [" (str/join " " refer) "]")
    true           (str "]")))

(defn spec->str
  "Render {:ns :as :refer} as a libspec string. Same contract and output as
   hive-shape.emit.ns-spec/spec->str: no alias defaulting, :refer is :all or
   a collection of names, and other keys (:rename, :exclude) are NOT rendered.
   Callers that must keep those options render them themselves (see
   recipes.tidy/render-libspec)."
  [spec]
  (let [fast (when (fast-shape? spec) (fast-render spec))]
    (if (and fast (<= (count fast) max-single-line))
      fast
      (ns-spec/spec->str spec))))

(def LibSpec
  "{:ns :as :refer}: tokens as symbols or strings, :refer :all or a
   collection of names. Other keys pass through unrendered."
  [:map
   [:ns [:maybe [:or :string :symbol]]]
   [:as {:optional true} [:maybe [:or :string :symbol]]]
   [:refer {:optional true} [:maybe [:or [:= :all] [:sequential [:or :string :symbol]]
                                     [:set [:or :string :symbol]]]]]])

(m/=> spec->str [:=> [:cat LibSpec] [:string {:min 2}]])
