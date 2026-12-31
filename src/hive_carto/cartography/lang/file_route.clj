;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.file-route
  "Which reader a `:file` request belongs to, decided from the path BEFORE
   any reader runs.

   A file a mounted language tier claims goes to that tier; a file whose
   extension the Clojure reader reads falls through to the Clojure path; any
   other extension is refused by name. Without the last rule a `.rs` file
   with no tier reached the Clojure reader, which answered
   `Invalid symbol: //!`.

   Pure: no tier lookup here; the caller passes the tier it found."
  (:require [clojure.string :as str]
            [hive-carto.cartography.lang.tier :as lang-tier]))

(def clojure-reader-extensions
  "Extensions the Clojure reader reads. A `:file` with one of these is the
   Clojure path's to answer."
  #{"clj" "cljc" "cljs" "cljd" "cljel" "cljr" "bb" "edn"})

(defn declared-name
  "The declaration-name part of `qn`: what follows its first `/`, or the
   whole qn when it has none. `crates.x.src.eval/jvm_static_member` names
   `jvm_static_member`; `Type::key` stays `Type::key`."
  [qn]
  (if-let [i (str/index-of qn "/")]
    (subs qn (inc i))
    qn))

(defn no-tier-message
  "Refusal prose for `op` on `file` when no tier owns it (`tier` nil) and its
   extension is not one the Clojure reader reads; nil otherwise. A path with
   no extension answers nil and stays with the Clojure path."
  [op file tier]
  (when-let [ext (lang-tier/extension file)]
    (when-not (or tier (contains? clojure-reader-extensions ext))
      (str op ": no tier for ." ext " — " file " has an extension no mounted"
           " language tier claims, and the Clojure reader does not read it."
           " Nothing was read or written."))))
