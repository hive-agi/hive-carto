;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.rename-sites
  "Promote: which of the sites a tier reports a rename may splice.

   A tier may answer a SUPERSET and grade each site's `:confidence`, 0.0 to
   1.0, in the declaration it was asked about. `judge` splits the sites by
   that grade; `held` refuses a write nobody decided on. A site without a
   grade is certain, so a tier that grades nothing is spliced in full.

   Pure: nothing here reads a file, and nothing here names a language."
  (:require [clojure.string :as str]
            [hive-carto.cartography.lang.schema :as ls]
            [malli.core :as m]))

(def grades
  "The one place a grade gets its meaning.

   `:certain`        the default threshold: a site at or above it is spliced.
                     Below 1.0, because tiers grade a use their front end
                     bound to the declaration, or reached through its import,
                     at 0.9, and keep 1.0 for the definition.
   `:other-binding`  a site at or below it is a use of something else. It is
                     named, and it does not hold a write."
  {:certain 0.9 :other-binding 0.1})

(def LeftAlone
  "A site a rename does not splice, and why."
  [:map
   [:file :string]
   [:line pos-int?]
   [:col pos-int?]
   [:confidence number?]
   [:verdict [:enum :uncertain :other-binding]]])

(def Judged
  "The sites of a rename, split. `:min-confidence` is absent when no site
   carried a grade, since then no threshold was applied."
  [:map
   [:splice [:sequential :map]]
   [:left-alone [:sequential LeftAlone]]
   [:min-confidence {:optional true} number?]])

(defn threshold
  "The grade to splice from: `stated` (a number, or its text) when the caller
   states one, else `:certain` of `grades`. A Failure when `stated` is no
   grade."
  [stated]
  (let [n (cond (nil? stated)    (:certain grades)
                (string? stated) (parse-double (str/trim stated))
                :else            stated)]
    (if (and (number? n) (<= 0 n 1))
      n
      {:error  (str "min-confidence " (pr-str stated) " is not a grade from 0.0 to 1.0")
       :reason :bad-min-confidence})))

(defn- place [site] (select-keys site [:file :line :col :end-col]))

(defn- misplaced
  "The Failure of an answer that puts two graded sites of ONE declaration at
   one place, or nil. One of the two names something elsewhere on the line, so
   a splice there may hit the wrong one."
  [sites]
  (when-let [[{:keys [file line col]}] (->> (filter :confidence sites)
                                            (map place)
                                            frequencies
                                            (some #(when (< 1 (val %)) %)))]
    {:error  (str file ":" line ":" col " is reported as two sites of one"
                  " declaration, so the tier misplaced one of them; nothing was written")
     :reason :site-mismatch}))

(defn- best-graded
  "`sites` with each graded place kept once, at its best grade.

   A rename that carries several declarations along asks for the sites of
   each, and one place can be another binding of the first and a use of the
   second. Ungraded sites pass through untouched."
  [sites]
  (let [graded (group-by place (filter :confidence sites))
        best   (map #(apply max-key :confidence %) (vals graded))]
    (into (vec (remove :confidence sites)) (sort-by (juxt :file :line :col) best))))

(defn- left-alone
  "The report row of a site that is not spliced."
  [{:keys [confidence] :as site}]
  (assoc (select-keys site [:file :line :col :confidence])
         :verdict (if (<= confidence (:other-binding grades)) :other-binding :uncertain)))

(defn judge
  "The sites of a rename split at the grade `stated` by the caller, or the
   default: Judged, or a Failure when `stated` is no grade or an answer
   contradicts itself. `answers` holds one vector of sites per declaration
   the rename carries."
  [answers stated]
  (let [from    (threshold stated)
        sites   (best-graded (into [] cat answers))
        splice? #(or (nil? (:confidence %)) (>= (:confidence %) from))]
    (or (when (ls/failure? from) from)
        (some misplaced answers)
        (cond-> {:splice     (filterv splice? sites)
                 :left-alone (mapv left-alone (remove splice? sites))}
          (some :confidence sites) (assoc :min-confidence from)))))

(defn- site-list
  "The first sites of `rows` as `file:line (grade)`, and how many more."
  [rows]
  (let [shown 5
        more  (- (count rows) shown)]
    (str (str/join ", " (map #(str (:file %) ":" (:line %) " (" (:confidence %) ")")
                             (take shown rows)))
         (when (pos? more) (str " and " more " more")))))

(defn held
  "`judged`, or the Failure that holds a write while a site may be a use of
   the declaration and the caller stated no threshold. Leaving such a site
   can break its caller and splicing it can break someone else's, so neither
   is done unasked."
  [{:keys [min-confidence] :as judged} stated]
  (let [open (filter (comp #{:uncertain} :verdict) (:left-alone judged))]
    (if (or (some? stated) (empty? open))
      judged
      (assoc (select-keys judged [:left-alone :min-confidence])
             :error (str (count open) " site(s) may be uses and are graded below "
                         min-confidence ": " (site-list open)
                         "; nothing was written. Pass :min-confidence " min-confidence
                         " to leave them alone, or a lower grade to rename them too")
             :reason :uncertain-sites))))

(m/=> threshold [:=> [:cat :any] [:or number? ls/Failure]])
(m/=> judge [:=> [:cat [:sequential [:sequential :map]] :any] [:or Judged ls/Failure]])
(m/=> held [:=> [:cat Judged :any] [:or Judged ls/Failure]])
