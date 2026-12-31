;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.reader-lines
  "Lines and comment lines of Clojure source exactly as the reader counts them.

   The reader that decides what is a comment ends a line at `\\n`, at `\\r\\n`
   and at a lone `\\r`. Any edit that addresses source by line number must cut
   the text at the same places, or a stray carriage return shifts every line
   below it by one and the edit lands on code. Which lines hold comments is
   asked of the reader too: a `;` line inside a string literal is text.

   Also here: a strict UTF-8 read, so a file that is not UTF-8 is refused
   rather than rewritten with replacement characters."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [rewrite-clj.zip :as z])
  (:import (java.nio ByteBuffer)
           (java.nio.charset CharacterCodingException CodingErrorAction
                             StandardCharsets)
           (java.nio.file Files)))

(defn line-starts
  "Offsets of the start of every line of `source`, as the reader numbers them:
   a line ends at `\\r\\n`, `\\n` or a lone `\\r`. Index 0 is line 1. Text after
   the last line break, even empty, is a line of its own."
  [^String source]
  (let [n (count source)]
    (loop [at 0, starts [0]]
      (if (>= at n)
        starts
        (let [c (.charAt source at)]
          (cond
            (= c \newline) (recur (inc at) (conj starts (inc at)))
            (= c \return)  (let [next-at (if (and (< (inc at) n)
                                                  (= \newline (.charAt source (inc at))))
                                           (+ at 2)
                                           (inc at))]
                             (recur next-at (conj starts next-at)))
            :else          (recur (inc at) starts)))))))

(defn content-end
  "Offset just past the text of 0-based line index `i`, its line break
   excluded. `starts` is `(line-starts source)`."
  [^String source starts i]
  (if (< (inc i) (count starts))
    (let [next-start (starts (inc i))]
      (if (and (>= next-start 2)
               (= \return (.charAt source (- next-start 2)))
               (= \newline (.charAt source (dec next-start))))
        (- next-start 2)
        (dec next-start)))
    (count source)))

(defn line-text
  "Text of 0-based line index `i`, its line break excluded."
  [^String source starts i]
  (subs source (starts i) (content-end source starts i)))

(defn comment-columns
  "{line column} (1-based) of every `;` comment node of `source` the reader
   sees, or nil when the source does not parse. With `top-level?` only nodes
   at the top level count, else nodes at any depth. A `#!` line reads as a
   comment node too, but it is an interpreter directive and is left out."
  ([source] (comment-columns source false))
  ([source top-level?]
   (try
     (let [step (if top-level? z/right* z/next*)
           root (z/of-string* (str source) {:track-position? true})
           loc0 (if top-level? (z/down* root) root)]
       (loop [loc loc0
              acc {}]
         (if (or (nil? loc) (z/end? loc))
           acc
           (recur (step loc)
                  (if (and (= :comment (z/tag loc))
                           (not (str/starts-with? (z/string loc) "#!")))
                    (let [[line col] (z/position loc)]
                      (assoc acc line col))
                    acc)))))
     (catch Exception _unparseable-source
       nil))))

(def ^:private names-only-resolver
  "Answers every alias, class and var question with the name it was asked
   about, so `::alias/k` and syntax-quote read without loading or resolving
   anything."
  (reify clojure.lang.LispReader$Resolver
    (currentNS [_] (ns-name *ns*))
    (resolveClass [_ sym] sym)
    (resolveAlias [_ sym] sym)
    (resolveVar [_ sym] sym)))

(defn reads?
  "True when the Clojure reader, the one `load-file` uses, reads every form of
   `source` to the end. Reader conditionals are allowed (as in a .cljc file),
   any tagged literal is accepted, and nothing is evaluated: `#=` and record
   literals are refused, as is anything else that would need evaluation."
  [source]
  (try
    (binding [*read-eval*              false
              *default-data-reader-fn* (fn [_tag value] value)
              *reader-resolver*        names-only-resolver]
      (let [rdr (clojure.lang.LineNumberingPushbackReader.
                 (java.io.StringReader. (str source)))
            eof (Object.)
            opts {:eof eof :read-cond :allow :features #{:clj}}]
        (loop []
          (if (identical? eof (read opts rdr))
            true
            (recur)))))
    (catch Exception _unreadable-source
      false)))

(defn parses?
  "True when `source` reads as Clojure source to the end, judged by both
   readers an edit here depends on: rewrite-clj, which the line and comment
   model is built from, and the Clojure reader, which loads the file. The
   second matters on its own: rewrite-clj reads a backslash before a line
   break as a character, which the Clojure reader refuses once a deleted
   comment line glues that backslash to the next token."
  [source]
  (and (reads? source)
       (try
         (let [root (z/of-string* (str source) {:track-position? true})]
           (loop [loc root]
             (if (or (nil? loc) (z/end? loc))
               true
               (recur (z/next* loc)))))
         (catch Exception _unparseable-source
           false))))

(defn decode-utf8
  "`bytes` decoded as UTF-8, or nil when they are not valid UTF-8."
  [^bytes bytes]
  (try
    (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                    (.onMalformedInput CodingErrorAction/REPORT)
                    (.onUnmappableCharacter CodingErrorAction/REPORT))
                  (ByteBuffer/wrap bytes)))
    (catch CharacterCodingException _not-utf8
      nil)))

(defn read-utf8
  "Contents of the file at `path` as a string. Throws ex-info with
   :reason :source/not-utf8 when the bytes are not valid UTF-8, since writing
   the decoded text back would replace every such byte."
  [path]
  (let [bytes (Files/readAllBytes (.toPath (io/file (str path))))]
    (or (decode-utf8 bytes)
        (throw (ex-info (str path " is not valid UTF-8; it is left untouched "
                             "rather than rewritten with replacement characters.")
                        {:reason :source/not-utf8 :path (str path)})))))
