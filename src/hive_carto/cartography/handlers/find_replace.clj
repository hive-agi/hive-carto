;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.find-replace
  "`carto find-replace`: exact-text find and replace in one source file of
   ANY language.

   The text is matched literally (no regex, no reader), so it works where a
   structural editor cannot address the code: a Go struct field, a Python
   docstring, a string inside a Clojure form. The match count is the guard:
   `expect` (default 1) must equal the number of non-overlapping occurrences
   of `find`, and zero or several matches when one was expected is refused
   with the count and the lines they sit on. A replace of every occurrence is
   an explicit `expect n`.

   Planning is pure (`plan`). The write is a raw splice over the smallest byte
   range spanning every match, so the edit inherits raw-splice's whole write
   path: the file lock, the hash guard against the read the plan was computed
   from, the language tier's post-write verdict, an ActionCommit journal entry
   and the immediate reindex. Preview by default; `apply? true` (or
   `preview? false`) writes."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.patch-scope :as patch-scope]
            [hive-carto.cartography.handlers.common :as common
             :refer [text-result coerce-int]]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]))

;; =============================================================================
;; Pure planning
;; =============================================================================

(defn match-indices
  "Char indices of every non-overlapping occurrence of `find` in `source`,
   scanning left to right. Pure."
  [^String source ^String find]
  (loop [from 0 acc []]
    (let [i (.indexOf source find (int from))]
      (if (neg? i)
        acc
        (recur (+ i (count find)) (conj acc i))))))

(defn- line-of
  "1-based line of char index `i` in `source`."
  [^String source i]
  (inc (count (filter #(= \newline %) (subs source 0 i)))))

(defn- utf8-count ^long [^String s]
  (alength (.getBytes s "UTF-8")))

(defn plan
  "Plan an exact-text replace. Pure.

   Input:  source, find (non-empty string), replace (string), expect (pos int).
   Output: {:ok {:count n :lines [..] :byte-range {:start :end} :new-text s
                 :new-source s}}
           | {:error {:reason kw :message s :count n :lines [..]}}.

   The byte range spans first match start to last match end; :new-text is
   that span with every match replaced, so text between matches is kept."
  [source find replace expect]
  (let [idx   (match-indices source find)
        n     (count idx)
        lines (mapv #(line-of source %) idx)]
    (if (not= n expect)
      {:error {:reason  (if (zero? n) :find/no-match :find/count-mismatch)
               :count   n
               :lines   lines
               :message (str "find-replace expected exactly " expect
                             " match" (when (not= 1 expect) "es") " of the find text, found " n
                             (when (pos? n) (str " (lines " (str/join ", " lines) ")"))
                             (cond
                               (zero? n) ". Nothing was written; re-read the file, the text may have changed."
                               (= 1 expect) ". Nothing was written; widen find until it is unique, or pass expect with the count to replace them all."
                               :else ". Nothing was written."))}}
      (let [start (first idx)
            end   (+ (peek idx) (count find))
            span  (subs source start end)
            ;; String match + String replacement is a LITERAL replace
            ;; (.replace), so `$1` or `\` in replace is never a group ref.
            new   (str/replace span find replace)]
        {:ok {:count      n
              :lines      lines
              :byte-range {:start (utf8-count (subs source 0 start))
                           :end   (utf8-count (subs source 0 end))}
              :new-text   new
              :new-source (str (subs source 0 start) new (subs source end))}}))))

;; =============================================================================
;; Handler
;; =============================================================================

(defn- resolve-file
  "Absolute path for `file`: as given when absolute, else resolved against
   the canonical root of `scope`. r/ok path | r/err."
  [file scope]
  (let [f (io/file file)]
    (if (.isAbsolute f)
      (r/ok (.getPath f))
      (let [root (when scope (patch-scope/scope->canonical-root scope))]
        (if (and root (r/ok? root))
          (r/ok (.getPath (io/file ^java.io.File (:ok root) ^String file)))
          (r/err :find/unresolvable-file
                 {:message (str "find-replace: " file " is relative and no scope root"
                                " resolves it; pass an absolute file or a scope")}))))))

(defn- refuse [m]
  (text-result (merge {:command "find-replace" :ok? false :applied? false} m)))

(defn- relabel
  "Re-label raw-splice's answer as this command's, adding the match facts."
  [result extra]
  (let [payload (common/result-payload result)]
    (if (map? payload)
      (text-result (merge payload {:command "find-replace" :via "raw-splice"} extra))
      result)))

(defn handle-find-replace
  "Exact-text find and replace in one file. See the namespace doc.

   Params: file (absolute, or relative to scope's root), scope, find
   (required, non-empty), replace (required string; empty deletes), expect
   (default 1), apply? / preview?."
  [{:keys [file scope find replace expect] :as params}]
  (let [expect (if (some? expect) (coerce-int expect) 1)]
    (cond
      (str/blank? (some-> file str))
      (refuse {:error "Provide :file (absolute, or relative to :scope's root)"})

      (not (and (string? find) (pos? (count find))))
      (refuse {:error "Provide non-empty string :find, the exact text to replace"})

      (not (string? replace))
      (refuse {:error "Provide string :replace (empty deletes the match)"})

      (not (and (integer? expect) (pos? expect)))
      (refuse {:error (str ":expect must be a positive integer, got " (pr-str (:expect params)))})

      :else
      (let [path (resolve-file file scope)]
        (if (r/err? path)
          (refuse {:file file :reason (:error path) :error (:message path)})
          (let [path (:ok path)
                f    (io/file path)]
            (if-not (.isFile f)
              (refuse {:file path :error "Target file does not exist"})
              (let [source (slurp f)
                    p      (plan source find replace expect)]
                (if-let [e (:error p)]
                  (refuse (merge {:file path :expect expect} e {:error (:message e)}))
                  (let [{:keys [count lines byte-range new-text]} (:ok p)]
                    (relabel
                     (raw-splice/handle-raw-splice
                      (-> (select-keys params [:scope :apply? :preview?])
                          (assoc :file path
                                 :byte-range byte-range
                                 :new-text new-text
                                 :planned-hash (fg/content-hash source))))
                     {:count count :expect expect :lines lines})))))))))))
