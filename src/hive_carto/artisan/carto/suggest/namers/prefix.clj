;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.namers.prefix
  "Longest-common-prefix namer: derives a target-ns suffix from the
   longest common `-`-delimited token prefix across the cluster's
   fn-names.

   Rationale: developers often encode an implicit sub-module through a
   shared kebab-case prefix — `parse-head`, `parse-body`, `parse-footer`
   all speak `parse-*`. That shared prefix is a strong, zero-cost signal
   for what the extracted namespace should be called.

   Algorithm given `qns` (set of `full.ns/fn-name` strings) and
   `source-ns`:
     1. Strip the ns portion from each qn → fn-name seq.
     2. Tokenize each fn-name on `-` → seq of token seqs.
     3. Compute the longest common prefix (element-wise equality) of
        those token seqs → seq of shared tokens.
     4. Re-join shared tokens with `-` and return
        `\"<source-ns>.<joined>\"`.

   Edge cases:
     - Empty `qns`                 → `\"<source-ns>.extracted\"` fallback.
     - No common prefix (token[0]
       differs across members)     → `\"<source-ns>.extracted\"` fallback.
     - Singleton `qns`             → use that qn's full fn-name as the
                                     suffix (the \"common prefix\" is the
                                     whole name).
     - Multi-token prefix
       (e.g. `[\"parse\" \"http\"]`)     → joined with `-` →
                                     `\"<source-ns>.parse-http\"`.

   The returned string is the fully-qualified target namespace — callers
   MUST NOT re-prepend `source-ns`."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.suggest.protocols :as p]))

(defn fn-name
  "Return the fn-name portion of a qn string (everything after `/`).
   If the qn has no `/`, returns the whole string — defensive fallback
   for non-namespaced symbols."
  [qn]
  (let [s (str qn)
        slash (.indexOf s "/")]
    (if (neg? slash)
      s
      (subs s (inc slash)))))

(defn tokens-of
  "Split a fn-name on `-` into a vector of non-empty tokens. Leading or
   trailing dashes are tolerated (empty segments dropped) so the prefix
   comparison stays well-defined."
  [fname]
  (->> (str/split (str fname) #"-")
       (remove str/blank?)
       vec))

(defn- longest-common-prefix
  "Return the longest common prefix (by element-wise =) of a seq of
   vectors. Empty input → empty vector. Single input → that input as
   vector. Mismatch at position 0 → empty vector."
  [seqs]
  (let [seqs (vec seqs)]
    (cond
      (empty? seqs) []
      (= 1 (count seqs)) (vec (first seqs))
      :else
      (let [min-len (apply min (map count seqs))]
        (loop [i 0
               acc (transient [])]
          (if (>= i min-len)
            (persistent! acc)
            (let [candidate (nth (first seqs) i)]
              (if (every? #(= candidate (nth % i)) seqs)
                (recur (inc i) (conj! acc candidate))
                (persistent! acc)))))))))

(defn common-suffix
  "The namespace suffix the shared `-`-token PREFIX of `qns` yields, or nil
   when there is none to yield.

   nil is the honest answer for 'this heuristic has nothing to say', and it is
   what lets a composing namer try a different signal instead of settling for
   `.extracted`. Public so `namers.role-token` can chain on it."
  [qns]
  (let [qns (seq qns)]
    (cond
      (nil? qns)
      nil

      (= 1 (count qns))
      (let [fname (fn-name (first qns))]
        (when-not (str/blank? fname) fname))

      :else
      (let [prefix (longest-common-prefix (map (comp tokens-of fn-name) qns))]
        (when (seq prefix) (str/join "-" prefix))))))

(defn- suggest
  "Pure implementation of suggest-name. Extracted from the defrecord
   body to keep the protocol method trivial and make REPL-level testing
   straightforward."
  [qns {:keys [source-ns]}]
  (let [source-ns (str source-ns)]
    (if-let [suffix (common-suffix qns)]
      (str source-ns "." suffix)
      (str source-ns ".extracted"))))

(defrecord PrefixNamer []
  p/INameSuggester
  (suggest-name [_ qns ctx]
    (suggest qns ctx)))

(defmethod p/make-namer :longest-common-prefix [_] (->PrefixNamer))
