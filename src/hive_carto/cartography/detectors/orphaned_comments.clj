;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.orphaned-comments
  "Read-only candidates for stranded top-level ;;; section headings.

   A heading is a candidate only if another heading or EOF arrives before
   the next top-level form. No source is ever modified; the reported range
   is for human review, not an authorization to delete comments."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [rewrite-clj.zip :as z]
            [clojure.java.io :as io]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.patch-scope :as patch-scope]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.comment-delete :as comment-delete]))

(defn source-findings
  "List heading blocks with no intervening top-level form. File-leading
   headings are retained as file documentation. Malformed source yields no
   findings rather than guessing which prose belongs to a form.

   :text is the block exactly as the file holds it (lines :line to :end-line
   joined by a newline, no trailing newline, a CRLF file's carriage returns
   kept) and :expected-hash its SHA-256, so a finding is a ready guard for
   `carto delete-comment`."
  [file source]
  (try
    (let [nodes (->> (iterate z/right* (z/of-string source {:track-position? true}))
                     (take-while some?)
                     (remove z/end?)
                     (keep (fn [loc]
                             (let [[line col] (z/position loc)
                                   text (z/string loc)
                                   tag (z/tag loc)]
                               (cond
                                 (and (= :comment tag) (= col 1)
                                      (str/starts-with? text ";;;"))
                                 {:kind :heading :line line}

                                 (not (contains? #{:whitespace :newline :comment :comma} tag))
                                 {:kind :form :line line}))))
                     vec)
          ;; Only adjacent ;;; lines belong to one heading. A blank line
          ;; separates blocks, even though whitespace is absent from nodes.
          blocks (reduce (fn [acc node]
                           (let [last-block (peek acc)]
                             (if (and (= :heading (:kind node))
                                      (= :heading (:kind last-block))
                                      (= (:line node) (inc (:end-line last-block))))
                               (conj (pop acc) (assoc last-block :end-line (:line node)))
                               (conj acc (if (= :heading (:kind node))
                                           (assoc node :end-line (:line node))
                                           node)))))
                         [] nodes)]
      (->> blocks
           (keep-indexed (fn [idx {:keys [kind line end-line]}]
                           (when (= kind :heading)
                             (let [preceding (subvec blocks 0 idx)
                                   following (subvec blocks (inc idx))
                                   next-boundary (first following)
                                   ;; The reader normalises line endings, so
                                   ;; the text is cut from the source itself.
                                   text (comment-delete/range-text source line end-line)]
                               (when (and (some #(= :form (:kind %)) preceding)
                                          (not= :form (:kind next-boundary)))
                                 {:qn (str file "/comment:" line)
                                  :file file
                                  :line line
                                  :end-line end-line
                                  :text text
                                  :expected-hash (fg/content-hash text)
                                  :reason "Top-level ;;; heading has no following form before the next heading or EOF; review before pruning"
                                  :confidence 0.7})))))
           vec))
    (catch Exception _
      [])))

(def search-limit
  "Row ceiling of the default scope search. One row is one indexed FORM, so
   the previous 5000 covered only the first few hundred files of a large
   scope and stopped there without a word. This sits at carto-search's own
   scroll ceiling; a search that still reaches it is reported, never trusted."
  200000)

(defn- default-search
  [scope]
  (cq/carto-search {:scope scope :ns-pattern "" :code-only? true
                    :limit search-limit}))

(defn- default-scope-root
  "Canonical project root of `scope` as a path string, or nil when the scope
   names no directory on this host."
  [scope]
  (let [root (patch-scope/scope->canonical-root scope)]
    (when (r/ok? root)
      (.getPath ^java.io.File (:ok root)))))

(defn under-root
  "Canonical path of `file` when it lies inside `root`, else nil. A relative
   `file` is read against `root`. A scope's index also holds rows for code it
   only REFERENCES (a dependency's macros, a sibling checkout), and a heading
   in someone else's file is not this scope's finding."
  [root file]
  (r/rescue nil
    (let [root-file (.getCanonicalFile (io/file root))
          raw       (io/file file)
          target    (.getCanonicalFile (if (.isAbsolute raw) raw (io/file root-file file)))]
      (when (.startsWith (.toPath target) (.toPath root-file))
        (.getPath target)))))

(defn- incomplete!
  "Record that this run did not see the whole scope, so the detector cache
   reports it :partial and refuses to store it. An empty answer from a
   cut-short run is not 'no findings'."
  [tag scope reason]
  (cerr/record-result! :orphaned-comments
                       (cerr/carto-err tag {:stage :orphaned-comments
                                            :scope scope
                                            :reason reason})))

(defn search-shortfall
  "Why `rows`, a scope search answer of at most `limit` rows, cannot be read
   as the whole scope, or nil when it can. Pure.

   :search-failed    its attached Result is an error (store unanswered,
                     budget exhausted)
   :search-truncated the store scroll saturated, or the row cap was reached"
  [rows limit]
  (let [result (cerr/result-of rows)]
    (cond
      (cerr/err? result)                 :search-failed
      (:truncated? (:ok result))         :search-truncated
      (>= (count rows) (long limit))     :search-truncated)))

(defn run-fn
  "Read the scope's indexed source files through the supplied ports. A
   detector finding is advisory and never invokes an edit operation.

   Ports (each optional): :search-files (fn [scope] -> rows carrying :file),
   :read-source (fn [path] -> text), :scope-root (fn [scope] -> root path).

   Only files inside the scope root are read. A run that could not see the
   whole scope (no resolvable root, a failed or saturated search, an indexed
   file that cannot be read) records an incomplete Result, which the detector
   cache turns into :partial true; its findings are then a lower bound, and
   an empty list is not 'none'."
  [{:keys [scope search-files read-source scope-root]}]
  (if (str/blank? scope)
    []
    (let [search (or search-files default-search)
          read!  (or read-source slurp)
          root   ((or scope-root default-scope-root) scope)]
      (if (str/blank? root)
        (do (incomplete! :carto/query-failed scope :scope-root-unresolved)
            [])
        (let [rows     (search scope)
              unread   (volatile! 0)
              findings (->> rows
                            (keep :file)
                            distinct
                            (keep #(under-root root %))
                            distinct
                            sort
                            (mapcat (fn [file]
                                      (let [text (r/rescue nil (read! file))]
                                        (if (string? text)
                                          (source-findings file text)
                                          (do (vswap! unread inc) [])))))
                            vec)]
          (when-let [reason (search-shortfall rows search-limit)]
            (incomplete! :carto/budget-exhausted scope reason))
          (when (pos? @unread)
            (incomplete! :carto/query-failed scope :source-unreadable))
          findings)))))

(core/register!
 :orphaned-comments
 {:name "orphaned-comments"
  :description "List stranded top-level ;;; headings inside the scope root for manual review; never delete. A finding's file, line range and expected-hash feed `carto delete-comment`."
  :run-fn #'run-fn
  :footprint {:ns-pattern-honored? false
              :form-types #{}
              :relations #{}
              :params-keys #{:scope :search-files :read-source :scope-root}}})
