;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.merge
  "Form-level three-way merge and scope-diff for worktree deltas.

   The unit of merge is a FORM addressed by a qualified name, not a line in a
   file. Two forms are the same when their read values are equal, so a pure
   reformat is never a change and never a conflict: the property a line-based
   merge cannot express.

   Pure: every fn takes and returns data (form source strings and qn->source
   maps), touches no index and no git. The index and git supply the three
   sides; this namespace is the algebra over them."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Form equivalence
;; =============================================================================

(defn read-form
  "Read one form from source string `s` to its value, or `::unreadable` when
   the reader refuses it. `*read-eval*` is bound off: comparing two forms must
   never execute one."
  [s]
  (if (or (nil? s) (str/blank? (str s)))
    ::blank
    (binding [*read-eval* false]
      (try (read-string (str s)) (catch Exception _ ::unreadable)))))

(defn equivalent?
  "True when source strings `a` and `b` denote the same form: equal read
   values, so whitespace, indentation and comments do not count. Two strings
   the reader cannot read are equivalent only when byte-identical, since the
   reader cannot vouch for their meaning."
  [a b]
  (let [ra (read-form a)
        rb (read-form b)]
    (if (or (= ::unreadable ra) (= ::unreadable rb))
      (= (str a) (str b))
      (= ra rb))))

(defn- same?
  "Equivalence lifted over ABSENCE: nil means the form is not present on a
   side. Two absences are the same; an absence and a presence are not."
  [a b]
  (cond
    (and (nil? a) (nil? b)) true
    (or (nil? a) (nil? b))  false
    :else                   (equivalent? a b)))

;; =============================================================================
;; Three-way merge of a single form
;; =============================================================================

(defn merge-form
  "Three-way merge of one form across `base` and two edits `ours`/`theirs`.
   Any side may be nil, meaning the form is ABSENT there (added or deleted).

   Returns `{:resolution R :value V}`:
     :unchanged  neither side moved      V = base
     :ours       only ours moved         V = ours    (nil = deleted by us)
     :theirs     only theirs moved        V = theirs  (nil = deleted by them)
     :both-same  both moved alike         V = ours
     :conflict   both moved, differently  V = {:base b :ours o :theirs t}

   Equality is `equivalent?`, so a reformat on one side alone resolves to the
   other side's text with no conflict."
  [base ours theirs]
  (let [o-still? (same? base ours)
        t-still? (same? base theirs)]
    (cond
      (and o-still? t-still?) {:resolution :unchanged :value base}
      o-still?                {:resolution :theirs :value theirs}
      t-still?                {:resolution :ours :value ours}
      (same? ours theirs)     {:resolution :both-same :value ours}
      :else                   {:resolution :conflict
                               :value {:base base :ours ours :theirs theirs}})))

;; =============================================================================
;; Three-way merge over a scope (qn -> source)
;; =============================================================================

(defn merge-forms
  "Three-way merge over `base`/`ours`/`theirs`, each a qn->source map. The qn
   universe is the union of the three.

   Returns
     {:merged      {qn source}   resolved forms, deletions omitted
      :conflicts   {qn {:base .. :ours .. :theirs ..}}
      :resolutions {qn resolution-keyword}
      :stats       {:unchanged n :ours n :theirs n :both-same n
                    :conflict n :deleted n :total n}
      :clean?      bool}          true when there are no conflicts"
  [base ours theirs]
  (let [qns   (into #{} (concat (keys base) (keys ours) (keys theirs)))
        cells (into {} (map (fn [qn]
                              [qn (merge-form (get base qn)
                                              (get ours qn)
                                              (get theirs qn))]))
                    qns)
        resolutions (into {} (map (fn [[qn c]] [qn (:resolution c)])) cells)
        conflicts   (into {} (keep (fn [[qn c]]
                                     (when (= :conflict (:resolution c))
                                       [qn (:value c)])))
                          cells)
        merged      (into {} (keep (fn [[qn c]]
                                     (when (not= :conflict (:resolution c))
                                       (when-let [v (:value c)]
                                         [qn v])))
                                   cells))
        deleted     (count (keep (fn [[_ c]]
                                   (when (and (not= :conflict (:resolution c))
                                              (nil? (:value c)))
                                     true))
                                 cells))
        tally       (frequencies (vals resolutions))]
    {:merged      merged
     :conflicts   conflicts
     :resolutions resolutions
     :stats       (merge {:unchanged 0 :ours 0 :theirs 0 :both-same 0 :conflict 0}
                         tally
                         {:deleted deleted :total (count qns)})
     :clean?      (empty? conflicts)}))

;; =============================================================================
;; Two-way scope diff, by meaning
;; =============================================================================

(defn diff-forms
  "Two-way diff of `before`/`after` qn->source maps, by MEANING. Returns
     {:added #{qn} :removed #{qn} :changed #{qn} :unchanged #{qn}}
   `changed` uses `equivalent?`, so a pure reformat lands in `unchanged`."
  [before after]
  (let [bk (set (keys before))
        ak (set (keys after))
        shared (filter ak bk)
        {:keys [changed unchanged]}
        (reduce (fn [acc qn]
                  (if (equivalent? (get before qn) (get after qn))
                    (update acc :unchanged conj qn)
                    (update acc :changed conj qn)))
                {:changed #{} :unchanged #{}}
                shared)]
    {:added     (into #{} (remove bk) ak)
     :removed   (into #{} (remove ak) bk)
     :changed   changed
     :unchanged unchanged}))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def ^:private Source [:maybe :string])
(def ^:private QnMap [:map-of :string Source])
(def ^:private Resolution [:enum :unchanged :ours :theirs :both-same :conflict])

(m/=> read-form [:=> [:cat Source] :any])
(m/=> equivalent? [:=> [:cat Source Source] :boolean])
(m/=> merge-form
      [:=> [:cat Source Source Source]
       [:map [:resolution Resolution] [:value :any]]])
(m/=> merge-forms
      [:=> [:cat QnMap QnMap QnMap]
       [:map
        [:merged [:map-of :string :string]]
        [:conflicts [:map-of :string :map]]
        [:resolutions [:map-of :string Resolution]]
        [:stats :map]
        [:clean? :boolean]]])
(m/=> diff-forms
      [:=> [:cat QnMap QnMap]
       [:map
        [:added [:set :string]]
        [:removed [:set :string]]
        [:changed [:set :string]]
        [:unchanged [:set :string]]]])
