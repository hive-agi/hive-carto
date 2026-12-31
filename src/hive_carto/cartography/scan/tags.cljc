;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.tags
  "Pure per-entry tag codec for the scan pipeline — the tag/prefix floor.
   Encodes and decodes the `file:` and `sha:` tags carried on per-file
   hash entries, plus the {file-path → entry} index, and owns `entry-tags`:
   the ONE carto tag vocabulary every producer emits through. No IO, no state.

   Host-free `.cljc`: clojure.core + clojure.string + malli, no interop — it
   loads on the JVM, on ClojureScript and on ClojureWasm."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def carto-tag "Public: used by scan (entry carto tag)." "carto")

(def perfile-hash-tag
  "Per-file hash entry tag for the CLOJURE tier. Unchanged string, because
   every hash row written before tiering existed carries it."
  "hash")

(def polyglot-hash-tag
  "Per-file hash entry tag for the POLYGLOT tier.

   A separate namespace, not a separate mechanism: the same
   `scan.hashes/store-hashes!*` writes both, parameterised by this tag. They
   must not share one namespace because the readers are asymmetric — a
   Clojure `sync` forwards every stale path to `scan-files!`, which would
   then hand a `.go` file to the Clojure parser."
  "hash-polyglot")

(def legacy-hashes-tag "Public: used by scan (legacy aggregate-hashes tag)." "hashes")
(def ^:private file-tag-prefix "file:")
(def ^:private sha-tag-prefix "sha:")

(defn extract-tag
  "The value carried by the first `prefix`-tagged element of `tags`, or nil.

   Total over a tag sequence holding nil or non-string elements: only a string
   element can match, and every other element is skipped rather than coerced."
  [prefix tags]
  (some (fn [t]
          (when (and (string? t) (str/starts-with? t prefix))
            (subs t (count prefix))))
        tags))

(defn file-path-tag
  "Encode a file path as the per-entry file tag: 'file:<path>'.
   Public: used by scan (per-file hash tagging)."
  [file-path]
  (str file-tag-prefix file-path))

(defn entry-file-path
  "Extract the file-path from a per-file hash entry's :tags, or nil.
   Public: used by scan + query.clj to rebuild the {file → sha} map."
  [entry]
  (extract-tag file-tag-prefix (:tags entry)))

(defn sha-tag
  "Encode a sha256 hex as the per-entry hash tag: 'sha:<hex>'.
   Public: used by scan (per-file hash tagging)."
  [sha]
  (str sha-tag-prefix sha))

(defn entry-sha
  "Extract the sha256 hex from a per-file hash entry's :tags, falling back
   to :content for legacy/untagged entries, or nil.
   Public: used by scan + query.clj for staleness detection."
  [entry]
  (or (extract-tag sha-tag-prefix (:tags entry))
      (:content entry)))

(defn build-path->entry
  "Build {file-path → entry} index from a seq of per-file hash entries.
   Entries without a 'file:' tag are skipped.
   Public: used by scan + query.clj."
  [entries]
  (reduce
    (fn [acc e]
      (if-let [fp (entry-file-path e)]
        (assoc acc fp e)
        acc))
    {}
    entries))

(defn entry-tags
  "Carto tag set for a single form. Pure.

   Emits `lang:<dialect>` when `:lang` is supplied, and `file:<path>`,
   `line:<n>`, `end-line:<n>` when known, so downstream consumers can project
   source location from tags without per-row file IO. Each is omitted rather
   than nil-filled when the caller does not have it.

   Input:  {:ns-name str :qualified str :form-type str :vis str
            :lang kw|nil :file str|nil :line int|nil :end-line int|nil}
   Output: vector of tag strings."
  [{:keys [ns-name qualified form-type vis lang file line end-line]}]
  (cond-> [carto-tag
           (str "ns:" ns-name)
           (str "form:" form-type)
           (str "vis:" vis)
           (str "qn:" qualified)
           (str "name:" (last (str/split qualified #"/")))]
    lang                (conj (str "lang:" (name lang)))
    (string? file)      (conj (str "file:" file))
    (integer? line)     (conj (str "line:" line))
    (integer? end-line) (conj (str "end-line:" end-line))))

;; =============================================================================
;; Value Objects
;; =============================================================================

(def EntryTagInput
  "Everything one form's tag set is derived from. `:lang`, `:file`, `:line`
   and `:end-line` are optional context — a caller without a path supplies
   none of them and the corresponding tags are simply absent."
  [:map
   [:ns-name   :string]
   [:qualified :string]
   [:form-type :string]
   [:vis       :string]
   [:lang {:optional true} [:maybe :keyword]]
   [:file {:optional true} [:maybe :string]]
   [:line {:optional true} [:maybe :int]]
   [:end-line {:optional true} [:maybe :int]]])

(def Tags
  "A carto entry's tag vector."
  [:sequential :string])

(def HashEntry
  "A per-file hash entry, as the staleness index reads it."
  [:map
   [:tags {:optional true} [:maybe [:sequential :any]]]
   [:content {:optional true} [:maybe :string]]])

(def schemas
  "Declarative {schema-key malli-form} bundle for the shared registry."
  {:carto.scan.tags/input      EntryTagInput
   :carto.scan.tags/tags       Tags
   :carto.scan.tags/hash-entry HashEntry})

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> file-path-tag [:=> [:cat :string] :string])

(m/=> sha-tag [:=> [:cat :string] :string])

(m/=> entry-file-path [:=> [:cat HashEntry] [:maybe :string]])

(m/=> entry-sha [:=> [:cat HashEntry] [:maybe :string]])

(m/=> build-path->entry
      [:=> [:cat [:sequential HashEntry]] [:map-of :string HashEntry]])

(m/=> entry-tags [:=> [:cat EntryTagInput] Tags])

(m/=> extract-tag
      [:=> [:cat :string [:maybe [:sequential :any]]] [:maybe :string]])
