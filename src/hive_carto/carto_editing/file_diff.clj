;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.file-diff
  "What a transaction did to its files, as unified diff text.

   The `:carto/operation-*` facts carry it, so a reader of the Carto Flow
   timeline sees the change an agent made and not only the paths it touched.

   Pure over pre-images and post-images. No diff library: the edit script is
   a longest-common-subsequence over lines once the common prefix and suffix
   are stripped, which leaves a small middle for the local edits a Carto
   operation makes. A middle too large to align is rendered as one
   replacement hunk instead of a quadratic table, and the whole text is
   bounded by `max-diff-chars`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]))

(def max-diff-chars
  "Bound of the diff text one fact carries; what is cut is stated as a count."
  32768)

(def max-aligned-lines
  "Per-side line bound of the middle the LCS aligns. Beyond it a file's
   change is one replacement hunk: still a unified diff, just not minimal."
  1500)

(def context-lines
  "Unchanged lines shown on each side of a change."
  3)

;; =============================================================================
;; Edit script
;; =============================================================================

(defn- lines
  [s]
  (if (= "" s) [] (str/split-lines s)))

(defn- common-prefix
  [a b]
  (let [n (min (count a) (count b))]
    (loop [i 0]
      (if (and (< i n) (= (nth a i) (nth b i)))
        (recur (inc i))
        i))))

(defn- common-suffix
  "Shared trailing lines of A and B beyond the first PREFIX lines."
  [a b prefix]
  (let [n (min (- (count a) prefix) (- (count b) prefix))]
    (loop [i 0]
      (if (and (< i n)
               (= (nth a (- (count a) 1 i)) (nth b (- (count b) 1 i))))
        (recur (inc i))
        i))))

(defn- lcs-script
  "Edit script [[:= line] [:- line] [:+ line] ...] turning XS into YS."
  [xs ys]
  (let [n (count xs)
        m (count ys)
        w (inc m)
        t (int-array (* (inc n) w))
        at (fn ^long [^long i ^long j] (aget t (+ (* i w) j)))]
    (doseq [i (range (dec n) -1 -1)
            j (range (dec m) -1 -1)]
      (aset t (+ (* i w) j)
            (int (if (= (nth xs i) (nth ys j))
                   (inc (at (inc i) (inc j)))
                   (max (at (inc i) j) (at i (inc j)))))))
    (loop [i 0 j 0 acc (transient [])]
      (cond
        (and (= i n) (= j m)) (persistent! acc)
        (= i n) (recur i (inc j) (conj! acc [:+ (nth ys j)]))
        (= j m) (recur (inc i) j (conj! acc [:- (nth xs i)]))
        (= (nth xs i) (nth ys j)) (recur (inc i) (inc j) (conj! acc [:= (nth xs i)]))
        (>= (at (inc i) j) (at i (inc j))) (recur (inc i) j (conj! acc [:- (nth xs i)]))
        :else (recur i (inc j) (conj! acc [:+ (nth ys j)]))))))

(defn- replace-script
  [xs ys]
  (into (mapv (fn [l] [:- l]) xs) (map (fn [l] [:+ l])) ys))

(defn edit-script
  "Edit script turning the lines of BEFORE into the lines of AFTER: the common
   prefix and suffix kept as [:= line], the middle aligned by LCS, or as one
   replacement when the middle exceeds `max-aligned-lines` on a side."
  [before after]
  (let [a (lines before)
        b (lines after)
        p (common-prefix a b)
        s (common-suffix a b p)
        mid-a (subvec a p (- (count a) s))
        mid-b (subvec b p (- (count b) s))]
    (-> (mapv (fn [l] [:= l]) (subvec a 0 p))
        (into (if (or (> (count mid-a) max-aligned-lines)
                      (> (count mid-b) max-aligned-lines))
                (replace-script mid-a mid-b)
                (lcs-script mid-a mid-b)))
        (into (map (fn [l] [:= l])) (subvec a (- (count a) s))))))

;; =============================================================================
;; Hunks
;; =============================================================================

(defn- hunk-ranges
  "[start end) index ranges of SCRIPT around its changes, each padded by
   `context-lines` and merged when their contexts would touch."
  [script]
  (let [changes (keep-indexed (fn [i [kind _]] (when (not= := kind) i)) script)
        groups (reduce (fn [gs i]
                         (let [g (peek gs)]
                           (if (and g (<= (- i (peek g)) (* 2 context-lines)))
                             (conj (pop gs) (conj g i))
                             (conj gs [i]))))
                       []
                       changes)]
    (mapv (fn [g]
            [(max 0 (- (first g) context-lines))
             (min (count script) (+ (peek g) context-lines 1))])
          groups)))

(defn hunk-count
  "Number of unified-diff hunks turning BEFORE into AFTER (0 when equal).
   Lets a transaction result show how many separate regions of a file it
   rewrote, so an op that changed more than it addressed is visible."
  [before after]
  (if (= before after)
    0
    (count (hunk-ranges (edit-script (or before "") (or after ""))))))

(defn- old-line? [[kind _]] (not= :+ kind))
(defn- new-line? [[kind _]] (not= :- kind))

(defn- hunk-header
  [before-old before-new old-n new-n]
  (str "@@ -" (if (zero? old-n) before-old (inc before-old)) "," old-n
       " +" (if (zero? new-n) before-new (inc before-new)) "," new-n " @@"))

(defn- render-hunk
  [script [start end]]
  (let [before (subvec script 0 start)
        body (subvec script start end)]
    (into [(hunk-header (count (filter old-line? before))
                        (count (filter new-line? before))
                        (count (filter old-line? body))
                        (count (filter new-line? body)))]
          (map (fn [[kind line]]
                 (str (case kind := " " :- "-" :+ "+") line)))
          body)))

(defn- header-lines
  "The `---` / `+++` pair naming PATH under a/ and b/ as git does, with
   /dev/null for the side that is absent. An absolute path loses its leading
   slash under the prefix, so `a//home/x` never appears."
  [path before after]
  (let [rel (str/replace path #"^/+" "")]
    [(str "--- " (if (nil? before) "/dev/null" (str "a/" rel)))
     (str "+++ " (if (nil? after) "/dev/null" (str "b/" rel)))]))

(defn unified-diff
  "Unified diff text of PATH going from BEFORE to AFTER, each a string or nil
   for an absent file. nil when they are equal."
  [path before after]
  (when (not= before after)
    (let [script (edit-script (or before "") (or after ""))]
      (str/join "\n"
                (into (header-lines path before after)
                      (mapcat #(render-hunk script %))
                      (hunk-ranges script))))))

;; =============================================================================
;; Transaction
;; =============================================================================

(defn file-change
  "What happened to a file whose content went from BEFORE to AFTER, each a
   string or nil for absent: :create, :modify, :delete, or nil for no change."
  [before after]
  (cond
    (= before after) nil
    (nil? before) :create
    (nil? after) :delete
    :else :modify))

(defn read-now
  "PATH's content as it is on disk, nil when the file is absent."
  [path]
  (let [f (io/file path)]
    (when (.isFile f) (slurp f))))

(defn- bound
  "[text truncated?]: TEXT cut to `max-diff-chars` with a closing note."
  [text]
  (if (<= (count text) max-diff-chars)
    [text false]
    [(str (subs text 0 max-diff-chars)
          "\n... diff truncated, " (- (count text) max-diff-chars) " more chars")
     true]))

(defn transaction-diff
  "The change a transaction made, from PRE-IMAGES ({path content}, a
   non-string content marking a file absent before) to the files as READ-FN
   reads them now (default: from disk). nil when no file changed; otherwise
   {:diff text :diff-truncated? bool :file-deltas [{:path :change}]}, files
   in path order."
  ([pre-images]
   (transaction-diff pre-images read-now))
  ([pre-images read-fn]
   (let [rows (->> pre-images
                   (sort-by key)
                   (keep (fn [[path before]]
                           (let [before (when (string? before) before)
                                 after (read-fn path)]
                             (when-let [change (file-change before after)]
                               {:path path
                                :change change
                                :diff (unified-diff path before after)})))))]
     (when (seq rows)
       (let [[text truncated?] (bound (str/join "\n" (map :diff rows)))]
         {:diff text
          :diff-truncated? truncated?
          :file-deltas (mapv #(select-keys % [:path :change]) rows)})))))

(def FileDelta
  [:map
   [:path :string]
   [:change [:enum :create :modify :delete]]])

(def TransactionDiff
  [:map
   [:diff :string]
   [:diff-truncated? :boolean]
   [:file-deltas [:vector FileDelta]]])

(m/=> edit-script [:=> [:cat :string :string] [:vector [:tuple [:enum := :- :+] :string]]])
(m/=> unified-diff [:=> [:cat :string [:maybe :string] [:maybe :string]] [:maybe :string]])
(m/=> file-change [:=> [:cat [:maybe :string] [:maybe :string]] [:maybe [:enum :create :modify :delete]]])
(m/=> transaction-diff [:function
                        [:=> [:cat map?] [:maybe TransactionDiff]]
                        [:=> [:cat map? fn?] [:maybe TransactionDiff]]])
