;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.source-forms
  "Reading top-level forms out of source this process did not write.

   One implementation. There were three — the macroexpand overlay's, the alias
   scanner's, and the static contract inferrer's — each private, each subtly
   different, and only the newest bound `*read-eval*`.

   SECURITY: `clojure.tools.reader` has its OWN `*read-eval*`, distinct from
   `clojure.core`'s and likewise defaulting to true. A `#=(...)` form in
   scanned source therefore EXECUTES at read time unless it is bound off.
   Every caller here scans arbitrary repository files, which is exactly the
   untrusted-input case.

   TOLERANT BY DESIGN: a reader error stops the sequence and returns the forms
   read so far. A scan must not abort a scope because one file is malformed —
   `raw-splice` exists precisely to repair those, and it cannot run if the
   scanner died first."
  (:require [clojure.tools.reader :as reader]
            [clojure.tools.reader.reader-types :as rt]
            [malli.core :as m]
            [hive-spi.log.ports :as log]))

(def default-features
  "Reader-conditional branches selected when a caller names none."
  #{:clj})

(defn read-forms
  "Every top-level form in `source`, as a vector.

   `features` selects reader-conditional branches — `#{:clj :cljs}` for a .cljc
   file that should index both. Returns the forms read before any reader error,
   never throws, and never evaluates `#=()`."
  ([source] (read-forms source default-features))
  ([source features]
   (binding [reader/*read-eval* false]
     (try
       (let [rdr (rt/source-logging-push-back-reader source 1)
             eof (Object.)]
         (loop [out (transient [])]
           (let [f (try
                     (reader/read {:eof eof :read-cond :allow :features features} rdr)
                     (catch Throwable t
                       (log/debug "read-forms halt:" (ex-message t))
                       eof))]
             (if (identical? f eof)
               (persistent! out)
               (recur (conj! out f))))))
       (catch Throwable t
         (log/debug "read-forms init failed:" (ex-message t))
         [])))))

(m/=> read-forms [:function
                  [:=> [:cat :string] [:vector :any]]
                  [:=> [:cat :string [:set :keyword]] [:vector :any]]])

(def ^:private reader-extensions
  "File extensions whose whole body the Clojure reader must accept, mapped to
   the reader-conditional features selected when reading them. Unselected
   branches are still read (suppressed), so one pass checks every branch's
   delimiters."
  {"clj"  #{:clj}
   "cljc" #{:clj}
   "cljs" #{:cljs}
   "cljd" #{:cljd}
   "bb"   #{:bb :clj}
   "edn"  #{:clj}})

(defn reader-features
  "Reader features for `path` when its extension names Clojure syntax the
   canonical reader validates, else nil (a .md or .py file is not checked)."
  [path]
  (when (string? path)
    (when-let [[_ ext] (re-find #"\.([A-Za-z]+)$" path)]
      (get reader-extensions ext))))

(m/=> reader-features [:=> [:cat :any] [:maybe [:set :keyword]]])

(def ^:private any-alias
  "Alias map answering every alias with itself: `::a/k` names an alias the
   file's own ns form declares, which this process never loaded. Validation
   is about syntax, so an alias resolves to a namespace of the same name
   instead of failing the read. The reader both looks it up and invokes it."
  (reify
    clojure.lang.ILookup
    (valAt [_ k] k)
    (valAt [_ k _] k)
    clojure.lang.IFn
    (invoke [_ k] k)
    (invoke [_ k _] k)))

(defn read-diagnostic
  "Read ALL of `source` with the canonical reader and return nil when every
   top-level form reads, or `{:line :col :message}` for the FIRST reader
   error. Line and column are tools.reader's own (1-based, the position the
   reader stood at when it failed -- one past a stray closing delimiter), so
   they agree with the `[line L, col C]` inside :message.

   STRICT, unlike `read-forms`: that reader stops quietly at the first error
   and returns what it read, which is right for a scan but means a prefix of
   well-formed forms says nothing about the file. A caller about to report a
   file valid must ask this instead.

   Never evaluates `#=()` (it is a reader error here); unknown tagged literals
   and unloaded `::alias/k` keywords read, because they are not syntax errors."
  ([source] (read-diagnostic source default-features))
  ([source features]
   (binding [reader/*read-eval* false
             reader/*alias-map* any-alias
             reader/*default-data-reader-fn* tagged-literal]
     (let [rdr (rt/indexing-push-back-reader source 1)
           eof (Object.)]
       (try
         (loop []
           (when-not (identical? eof (reader/read {:eof eof :read-cond :allow
                                                   :features features}
                                                  rdr))
             (recur)))
         nil
         (catch Throwable t
           (let [data (ex-data t)]
             {:line    (or (:line data) (rt/get-line-number rdr))
              :col     (or (:column data) (rt/get-column-number rdr))
              :message (or (ex-message t) (.getName (class t)))})))))))

(m/=> read-diagnostic
      [:function
       [:=> [:cat :string]
        [:maybe [:map [:line :int] [:col :int] [:message :string]]]]
       [:=> [:cat :string [:set :keyword]]
        [:maybe [:map [:line :int] [:col :int] [:message :string]]]]])
