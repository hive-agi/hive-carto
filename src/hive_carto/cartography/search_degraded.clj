;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.search-degraded
  "Which search modes ran but could not contribute to a multi-search answer."
  (:require [clojure.string :as str]))

(defn degraded
  "{mode reason} for every mode in MODES-RUN that could not contribute:
   :errored when ERRORS (seq of {:mode ...}) names it, and :semantic :empty
   when the semantic arm ran without error and PER-MODE counts no hits for
   it (no embeddings for the scope, or a dead vector store). Empty map when
   every mode contributed. Pure."
  [modes-run per-mode errors]
  (let [errored (into {} (map (fn [{:keys [mode]}] [mode :errored])) errors)
        ran     (set modes-run)]
    (cond-> errored
      (and (ran :semantic)
           (not (contains? errored :semantic))
           (zero? (get per-mode :semantic 0)))
      (assoc :semantic :empty))))

(defn semantic-reason
  "A semantic-grep `r/err` -> the :reason recorded for its scope: the error
   category, then the backend's own cause when the err carries one. Pure."
  [res]
  (str "semantic-grep: " (:error res)
       (when-let [c (:cause res)] (str " (" c ")"))))

(defn vector-skip
  "The recorded ERRORS over the searched SCOPES -> the vector-leg marker, or
   nil. Pure.

   When the semantic (vector) leg failed, a ranked answer built from the tag
   and structural legs must SAY so. Without
   it a dead or stalled store (:carto/vector-store-unresponsive) reads as an
   ordinary result that just happens to be structural.

   :vector-skipped? true when the leg failed for EVERY scope, so no row of
   the answer is embedding-sourced. :vector-partial? true when it failed for
   some scopes and answered for others. Either way :vector-skip-reasons
   lists [{:scope :reason}] per failed scope. The keys carry no namespace on
   purpose: the JSON encoder drops it, and \"skipped?\" alone would not say
   which leg."
  [errors scopes]
  (let [sem    (filterv #(= :semantic (:mode %)) errors)
        failed (into #{} (map :scope) sem)]
    (when (seq sem)
      {(if (every? failed scopes) :vector-skipped? :vector-partial?) true
       :vector-skip-reasons (mapv #(select-keys % [:scope :reason]) sem)})))

(def ^:private stop-words
  #{"the" "and" "for" "with" "that" "this" "from" "into" "what" "where"
    "when" "which" "how" "does" "are" "not" "all" "any" "its" "who" "why"})

(defn- word-char?
  "True for a character that can sit inside a form name."
  [c]
  (or (Character/isLetterOrDigit (char c))
      (contains? #{\_ \- \! \? \* \+ \< \> \=} c)))

(defn lexical-pattern
  "A natural-language QUERY -> a carto_search `/regex/` name-pattern that
   matches a form name containing any of the query's words, ignoring case;
   nil when no word remains. A word is a run of `word-char?` characters of 3
   or more, minus `stop-words`; at most 8 are kept, in query order. Pure."
  [query]
  (when (string? query)
    (let [words (->> (str/lower-case query)
                     (partition-by word-char?)
                     (filter (comp word-char? first))
                     (map #(apply str %))
                     (remove #(or (< (count %) 3) (stop-words %)))
                     distinct
                     (take 8))]
      (when (seq words)
        (str "/(?i)(?:" (str/join "|" (map #(java.util.regex.Pattern/quote %) words)) ")/")))))
