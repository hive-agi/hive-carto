;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.comment-delete
  "Plan the removal of a bounded block of comment lines.

   Form-addressed edits cannot reach a comment that belongs to no form: a
   stranded `;;;` heading left behind by deleted forms had to be removed with a
   text editor. This is the pure half of the op that reaches it. A plan is
   accepted only when all of these hold:

     - the range is a small, in-bounds, 1-based inclusive line range;
     - the caller states what it expects to delete, as the exact text of the
       range or its SHA-256, and the file still holds exactly that;
     - every line of the range is a comment and nothing else, as the reader
       sees it (a `;` line inside a string literal is not a comment);
     - the file still parses once the lines are gone.

   Lines are numbered as the reader numbers them (`\\n`, `\\r\\n` and a lone
   `\\r` each end a line; see `hive-carto.carto-editing.reader-lines`), so the
   range the reader calls a comment is the range that is cut.

   Nothing outside the range changes, not even neighbouring blank lines or the
   line breaks of other lines. Effects (reading the file, the guarded write)
   stay in the handler."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.reader-lines :as rl]))

(def max-lines
  "Most lines one plan may remove. A comment block longer than this is not a
   stray heading, and deleting it deserves more than one guarded call."
  200)

(defn- comment-only?
  "True when 1-based `line-no` holds a reader comment node preceded only by
   whitespace."
  [comments source starts line-no]
  (when-let [col (get comments line-no)]
    (str/blank? (subs (rl/line-text source starts (dec line-no)) 0 (dec col)))))

(defn- refusal
  [reason message & {:as extra}]
  (merge {:error message :reason reason} extra))

(defn- span-text
  "Source text from the start of 1-based line `start-line` to the end of the
   text of `end-line`, inner line breaks exactly as the file holds them."
  [source starts start-line end-line]
  (subs source (starts (dec start-line)) (rl/content-end source starts (dec end-line))))

(defn range-text
  "The text of 1-based inclusive lines `start-line`..`end-line` of `source`,
   as the reader numbers lines, with the file's own inner line breaks and no
   trailing one, or nil when out of bounds."
  [source start-line end-line]
  (let [source (str source)
        starts (rl/line-starts source)]
    (when (and (pos-int? start-line) (pos-int? end-line)
               (<= start-line end-line (count starts)))
      (span-text source starts start-line end-line))))

(defn- without-lines
  "`source` with 1-based lines `start-line`..`end-line` removed together with
   one line break: the one ending the range, or, for a range that runs to the
   end of the file, the one before it."
  [source starts start-line end-line]
  (if (< end-line (count starts))
    (str (subs source 0 (starts (dec start-line)))
         (subs source (starts end-line)))
    (subs source 0 (if (> start-line 1)
                     (rl/content-end source starts (- start-line 2))
                     0))))

(defn plan
  "Plan deleting lines `start-line`..`end-line` (1-based, inclusive) of
   `source`, guarded by `expected-text` and/or `expected-hash` (SHA-256 hex of
   the range text, an optional sha256: prefix allowed). When both guards are
   given both must hold.

   -> {:start-line :end-line :removed-lines n :text str :hash str
       :new-content str}
    | {:error msg :reason kw ...}

   Reasons: :comment/bad-range :comment/range-too-large :comment/out-of-range
   :comment/guard-required :comment/unparseable :comment/not-a-comment
   :comment/guard-mismatch :comment/breaks-source."
  [source {:keys [start-line end-line expected-text expected-hash]}]
  (let [source    (str source)
        starts    (rl/line-starts source)
        end-line  (or end-line start-line)
        want-hash (fg/normalize-hash expected-hash)
        want-text (when-not (str/blank? expected-text)
                    (str/trim-newline expected-text))]
    (cond
      (not (and (pos-int? start-line) (pos-int? end-line)
                (<= start-line end-line)))
      (refusal :comment/bad-range
               "Provide start-line and end-line as 1-based integers with start-line <= end-line.")

      (> (inc (- end-line start-line)) max-lines)
      (refusal :comment/range-too-large
               (str "A comment delete removes at most " max-lines
                    " lines per call; the range holds "
                    (inc (- end-line start-line)) "."))

      (> end-line (count starts))
      (refusal :comment/out-of-range
               (str "Line " end-line " is past the end of the file ("
                    (count starts) " lines).")
               :line-count (count starts))

      (and (nil? want-hash) (nil? want-text))
      (refusal :comment/guard-required
               (str "Provide expected-text (the exact lines to delete) or "
                    "expected-hash (their SHA-256), so a range that drifted "
                    "since it was read is refused instead of deleted."))

      :else
      (let [text     (span-text source starts start-line end-line)
            hash     (fg/content-hash text)
            comments (rl/comment-columns source)
            foreign  (when comments
                       (first (remove #(comment-only? comments source starts %)
                                      (range start-line (inc end-line)))))]
        (cond
          (nil? comments)
          (refusal :comment/unparseable
                   "The file does not parse, so its comment lines cannot be told from code.")

          foreign
          (refusal :comment/not-a-comment
                   (str "Line " foreign " is not a comment-only line; a comment "
                        "delete removes comment lines and nothing else.")
                   :line foreign
                   :line-text (rl/line-text source starts (dec foreign)))

          (or (and want-text (not= want-text (str/trim-newline text)))
              (and want-hash (not= want-hash hash)))
          (refusal :comment/guard-mismatch
                   (str "Lines " start-line "-" end-line " no longer hold the "
                        "expected text. Re-read the range and plan again.")
                   :actual-text text
                   :actual-hash hash)

          :else
          (let [new-content (without-lines source starts start-line end-line)]
            (if-not (rl/parses? new-content)
              (refusal :comment/breaks-source
                       "Removing these lines would leave a file that does not parse.")
              {:start-line    start-line
               :end-line      end-line
               :removed-lines (inc (- end-line start-line))
               :text          text
               :hash          hash
               :new-content   new-content})))))))
