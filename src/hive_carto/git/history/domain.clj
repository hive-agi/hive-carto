;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.git.history.domain
  "Pure half of `carto history`: the query value, the git argv it means, and
   the commits git's answer parses into. No process, no filesystem.

   A query asks one of three things:
     :commit  one commit, with the files it touched   (git show)
     :range   the commits that touched a line range   (git log -L)
     :paths   the commits that touched these paths    (git log -- paths)
   With none of them it is the repository's recent log."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; Value objects
;;; ---------------------------------------------------------------------------

(def LineRange
  "A 1-based inclusive line range of one repo-relative file."
  [:map [:file :string] [:start pos-int?] [:end pos-int?]])

(def HistoryQuery
  [:map
   [:paths {:optional true} [:vector :string]]
   [:range {:optional true} LineRange]
   [:commit {:optional true} :string]
   [:rev {:optional true} :string]
   [:limit {:optional true} pos-int?]
   [:since {:optional true} :string]
   [:until {:optional true} :string]
   [:author {:optional true} :string]
   [:grep {:optional true} :string]
   [:pickaxe {:optional true} :string]
   [:no-merges? {:optional true} :boolean]])

(def Commit
  [:map
   [:sha :string] [:short :string] [:date :string] [:author :string]
   [:subject :string] [:files [:vector :string]]])

(def default-limit 20)
(def max-limit 500)

(def ^:private field-sep "\u001f")
(def ^:private record-sep "\u001e")

(def log-format
  "One record per commit: a record separator, then sha, short sha, ISO date,
   author and subject split by a unit separator."
  "--format=%x1e%H%x1f%h%x1f%aI%x1f%an%x1f%s")

;;; ---------------------------------------------------------------------------
;;; Promote: validation
;;; ---------------------------------------------------------------------------

(def ^:private ref-re
  "A revision or commit name. No leading dash, so it can never be read as a
   git option."
  #"^[0-9A-Za-z._/~^@{}][0-9A-Za-z._/~^@{}-]*$")

(defn- ref-ok? [s] (boolean (and (string? s) (re-matches ref-re s))))

(defn query-problem
  "nil when `query` can be asked, else an error Result naming why. Pure."
  [{:keys [paths range commit rev pickaxe] :as query}]
  (cond
    (not (m/validate HistoryQuery query))
    (r/err :history/invalid-query
           {:message "query does not conform to HistoryQuery"
            :explain (str (m/explain HistoryQuery query))})

    (and commit (not (ref-ok? commit)))
    (r/err :history/bad-ref {:message (str "not a commit name: " commit)})

    (and rev (not (ref-ok? rev)))
    (r/err :history/bad-ref {:message (str "not a revision: " rev)})

    (and commit (or range (seq paths) pickaxe))
    (r/err :history/exclusive
           {:message "commit asks for one commit; drop paths, range and pickaxe"})

    (and range (or (seq paths) pickaxe))
    (r/err :history/exclusive
           {:message "a line range already names its file; drop paths and pickaxe"})

    (and range (< (:end range) (:start range)))
    (r/err :history/bad-range {:message "range end is before its start"})

    (some #(or (str/blank? %) (str/starts-with? % "-")) paths)
    (r/err :history/bad-path {:message "a path is blank or starts with a dash"})

    :else nil))

(m/=> query-problem [:=> [:cat :map] [:maybe :map]])

;;; ---------------------------------------------------------------------------
;;; Promote: argv
;;; ---------------------------------------------------------------------------

(defn- clamp-limit [limit]
  (-> (or limit default-limit) (max 1) (min max-limit)))

(defn log-argv
  "The git argv that answers `query`. Every user value travels as ONE argv
   word glued to its flag, and paths only after `--`, so no value can become
   an option. Pure."
  [{:keys [paths range commit rev limit since until author grep pickaxe no-merges?]}]
  (if commit
    ["show" log-format "--name-only" commit]
    (cond-> ["log" log-format (str "--max-count=" (clamp-limit limit))]
      no-merges?                    (conj "--no-merges")
      since                         (conj (str "--since=" since))
      until                         (conj (str "--until=" until))
      author                        (conj (str "--author=" author))
      grep                          (conj (str "--grep=" grep) "--regexp-ignore-case")
      pickaxe                       (conj (str "-S" pickaxe))
      range                         (conj "--no-patch"
                                          (str "-L" (:start range) "," (:end range)
                                               ":" (:file range)))
      (not range)                   (conj "--name-only")
      (and (not range) (= 1 (count paths))) (conj "--follow")
      rev                           (conj rev)
      (and (not range) (seq paths)) (into (cons "--" paths)))))

(m/=> log-argv [:=> [:cat HistoryQuery] [:vector :string]])

;;; ---------------------------------------------------------------------------
;;; Promote: parse + summarize
;;; ---------------------------------------------------------------------------

(defn- parse-record [rec range-file]
  (let [[header & more] (str/split-lines rec)
        [sha short date author subject] (str/split (or header "") (re-pattern field-sep) -1)]
    {:sha     (or sha "")
     :short   (or short "")
     :date    (or date "")
     :author  (or author "")
     :subject (or subject "")
     :files   (if range-file
                [range-file]
                (into [] (remove str/blank?) more))}))

(defn parse-log
  "Commits from git stdout written with `log-format`. `range-file` is the file
   of a -L query, whose output names no files. Pure."
  [out range-file]
  (into []
        (comp (remove str/blank?)
              (map #(parse-record % range-file))
              (filter #(seq (:sha %))))
        (str/split (or out "") (re-pattern record-sep))))

(m/=> parse-log [:=> [:cat [:maybe :string] [:maybe :string]] [:vector Commit]])

(defn- top [n freqs]
  (into [] (take n) (sort-by (comp - val) freqs)))

(defn summarize
  "The answer for `query` over `commits`: the commits plus who and what they
   touched, most first. Pure."
  [query commits]
  {:query      query
   :count      (count commits)
   :truncated? (and (nil? (:commit query))
                    (= (count commits) (clamp-limit (:limit query))))
   :authors    (top 10 (frequencies (map :author commits)))
   :files      (top 25 (frequencies (mapcat :files commits)))
   :commits    commits})

(m/=> summarize [:=> [:cat HistoryQuery [:vector Commit]] :map])
