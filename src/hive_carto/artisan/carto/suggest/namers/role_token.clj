;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.namers.role-token
  "Role-token namer: the shared `-`-token that most of a cluster's fn-names
   agree on, wherever it sits in the name.

   Why this exists
   ---------------
   `namers.prefix` only fires when every member shares the SAME FIRST token.
   Real clusters rarely do. `parse-request`, `decode-request` and
   `validate-request` are obviously the request module, but their first tokens
   all differ, so the prefix namer had nothing to say and every candidate came
   back as `<source-ns>.extracted` — a name that identifies nothing and is the
   same for every cluster, so a suggestion list of ten was ten identical names.

   The role token is the fix: count tokens across the whole cluster instead of
   matching them positionally.

   Algorithm given `qns` and `source-ns`
     1. The prefix namer gets first refusal — an actual shared prefix is a
        stronger signal than a frequency count, and keeps existing suggestions
        stable.
     2. Otherwise tally every `-`-token across the cluster's fn-names, minus
        `generic-tokens`.
     3. Keep tokens carried by at least `min-share` of the members (default
        half, and never fewer than two) — a token one member happens to use is
        not a role.
     4. Win by count, then by longer token, then alphabetically. The tie-break
        chain is total, so the same cluster always names itself the same way.
     5. Nothing survives -> nil, and the caller falls back.

   Returns the FULLY-QUALIFIED target namespace. Callers MUST NOT re-prepend
   `source-ns`."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.suggest.namers.prefix :as prefix]
            [hive-carto.artisan.carto.suggest.protocols :as p]))

(def generic-tokens
  "Tokens that carry no module identity. Deliberately short: a stoplist that
   grows starts eating real domain words. These are the ones that describe HOW
   a fn is written rather than WHAT it is about, plus the bare type/verb noise
   that shows up in every namespace alike."
  #{"a" "an" "the" "of" "to" "with" "and" "or" "is" "has"
    "get" "set" "put" "make" "new" "do" "fn" "impl" "helper" "helpers"
    "util" "utils" "misc" "tmp" "temp" "x" "y" "it" "this" "that"})

(defn- token-tally
  "Map of token -> how many DISTINCT cluster members carry it. Counting
   members, not occurrences, stops one fn named `parse-parse-parse` from
   outvoting three siblings."
  [fn-names]
  (->> fn-names
       (map (fn [n] (set (remove generic-tokens (prefix/tokens-of n)))))
       (reduce (fn [acc toks]
                 (reduce (fn [a t] (update a t (fnil inc 0))) acc toks))
               {})))

(defn role-token
  "The token that best names this cluster's role, or nil.

   `min-share` is the fraction of members that must carry a token for it to
   count as a role (default 1/2, floored at 2 members)."
  ([fn-names] (role-token fn-names 1/2))
  ([fn-names min-share]
   (let [fn-names (->> fn-names (map str) (remove str/blank?) seq)]
     (when fn-names
       (let [n         (count fn-names)
             threshold (max 2 (long (Math/ceil (* (double min-share) n))))]
         (->> (token-tally fn-names)
              (filter (fn [[_ c]] (>= c threshold)))
              ;; Total order: count desc, then token length desc, then
              ;; alphabetical. Determinism matters more than the tie-break
              ;; itself — the same cluster must not drift name between runs.
              (sort-by (fn [[t c]] [(- c) (- (count t)) t]))
              ffirst))))))

(defn- suggest
  "Pure implementation of suggest-name: prefix first, then role token, then
   the `.extracted` fallback the other two exist to avoid."
  [qns {:keys [source-ns]}]
  (let [source-ns (str source-ns)
        fn-names  (map prefix/fn-name qns)]
    (if-let [suffix (or (prefix/common-suffix qns)
                        (role-token fn-names))]
      (str source-ns "." suffix)
      (str source-ns ".extracted"))))

(defrecord RoleTokenNamer []
  p/INameSuggester
  (suggest-name [_ qns ctx]
    (suggest qns ctx)))

(defmethod p/make-namer :role-token [_] (->RoleTokenNamer))
