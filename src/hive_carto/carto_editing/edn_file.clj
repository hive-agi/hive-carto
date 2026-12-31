;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.edn-file
  "Comment/format-preserving read + structural edit for .edn config files
   (deps.edn, bb.edn, tests.edn) — the .edn analogue of the .clj form-editing
   primitives. carto is otherwise .clj-only: read-file renders form metadata and
   there is no write primitive for .edn.

   Pure string->string transforms over borkdude.rewrite-edn nodes; all IO
   (slurp/spit) lives in the handler. `key-path` segments arrive as strings from
   the MCP boundary and are edn-read here (\":aliases\" -> :aliases, \"foo/bar\"
   -> symbol foo/bar) so the JSON transport can address keyword/symbol map keys."
  (:require [borkdude.rewrite-edn :as re]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :as r]))

(defn read-region
  "Restrict `text` to the 1-based inclusive [start end] line region, or return
   the whole text when `region` is nil. Pure."
  [text region]
  (if (and (vector? region) (= 2 (count region)))
    (let [[s e] region
          lines (str/split-lines text)
          n     (count lines)
          s'    (max 1 (long s))
          e'    (min n (long e))]
      (if (<= s' e')
        (str/join "\n" (subvec (vec lines) (dec s') e'))
        ""))
    text))

(defn parse-key-path
  "Turn a seq of raw path segments into edn values. Strings are edn-read so
   \":k\" -> :k, \"sym\" -> symbol, \"0\" -> 0; non-strings pass through.
   Returns {:path [..]} or {:error msg} when a segment can't be read."
  [key-path]
  (r/rescue {:error "key-path segment is not readable edn"}
    {:path (mapv (fn [seg]
                   (if (string? seg) (edn/read-string seg) seg))
                 (or key-path []))}))

(defn get-in-edn
  "Parsed value at `key-path` (raw segments), or the whole parsed value when the
   path is empty. Returns {:value v} or {:error msg}. Does not preserve
   formatting — this is the READ path."
  [text key-path]
  (let [{:keys [path error]} (parse-key-path key-path)]
    (if error
      {:error error}
      (r/rescue {:error "file is not readable edn"}
        (let [data (edn/read-string text)]
          {:value (if (seq path) (get-in data path) data)})))))

(defn- reindent-continuation-lines
  "Prepend `col` spaces to every non-blank line after the first in `s`,
   preserving the relative indent of the remaining lines.

   Returns `s` unchanged when `col` is nil or not positive, when `s` is
   single-line, or when the shift would change the value `s` reads as (a
   multi-line string literal)."
  [s col]
  (if (or (nil? s) (nil? col) (not (pos? col)) (not (str/includes? s "\n")))
    s
    (let [pad     (apply str (repeat col \space))
          shifted (str/replace s #"\n(?=[^\n])" (fn [_] (str "\n" pad)))
          rd      (fn [x] (r/rescue ::unreadable (edn/read-string x)))
          before  (rd s)
          after   (rd shifted)]
      (if (and (not= ::unreadable before) (= before after))
        shifted
        s))))

(defn- probe-column
  "0-based column at which the value for `path` lands when assoc'd into `text`,
   measured by rendering a sentinel token at that position.

   Returns nil when the token already occurs in `text`, when the assoc fails, or
   when the token cannot be located in the render."
  [text path]
  (let [token "__CARTO_EDN_COL_PROBE__"]
    (when-not (str/includes? text token)
      (r/rescue nil
        (let [rendered (str (re/assoc-in (re/parse-string text) path
                                         (re/parse-string token)))]
          (when-let [i (str/index-of rendered token)]
            (if-let [nl (str/last-index-of rendered "\n" i)]
              (- i nl 1)
              i)))))))

(defn assoc-in-edn
  "Comment/format-preserving assoc-in: set `key-path` (raw segments) to the edn
   value parsed from `value-str`. Creates intermediate maps as needed.

   Continuation lines of a multi-line `value-str` are re-indented to the column
   the value lands at, except when that shift would alter the value (multi-line
   string literals), in which case `value-str` is spliced verbatim.

   Formatting and comments elsewhere in `text` are preserved. The value at
   `key-path` is replaced wholesale, so comments inside the previous value are
   not preserved.

   Returns {:text new-text} or {:error msg}. Requires a non-empty path."
  [text key-path value-str]
  (let [{:keys [path error]} (parse-key-path key-path)]
    (cond
      error         {:error error}
      (empty? path) {:error "assoc-in needs a non-empty key-path"}
      (str/blank? (str value-str)) {:error "assoc-in needs a value (new-body edn source)"}
      :else
      (r/rescue {:error "edn assoc-in failed (unreadable file or value)"}
        (let [src    (str value-str)
              body   (if (str/includes? src "\n")
                       (reindent-continuation-lines src (probe-column text path))
                       src)
              node   (re/parse-string text)
              valnod (re/parse-string body)
              out    (re/assoc-in node path valnod)]
          {:text (str out)})))))

(defn dissoc-in-edn
  "Comment/format-preserving removal of the value at `key-path` (raw segments).
   Returns {:text new-text} or {:error msg}. Requires a non-empty path."
  [text key-path]
  (let [{:keys [path error]} (parse-key-path key-path)]
    (cond
      error         {:error error}
      (empty? path) {:error "dissoc-in needs a non-empty key-path"}
      :else
      (r/rescue {:error "edn dissoc-in failed (unreadable file)"}
        (let [node   (re/parse-string text)
              parent (butlast path)
              leaf   (last path)
              out    (if (seq parent)
                       (re/update-in node (vec parent) #(re/dissoc % leaf))
                       (re/dissoc node leaf))]
          {:text (str out)})))))
