(ns hive-carto.artisan.carto.apply.propagation.build-constraint
  "Why a re-index found zero rows for a Go file that carries a build constraint.

   A Go file whose header holds `//go:build <expr>` (or the older
   `// +build <expr>`) is compiled only when the expression holds. The Go
   front end reads the module's default build, so a file tagged for another
   build (`integration`, `e2e`, another GOOS) yields no rows. That is the
   expected answer for a write that landed, not a failed scan.

   Pure: the caller reads the file's text; nothing here touches disk."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def ^:private constraint-prefixes
  "Line prefixes that open a Go build constraint."
  ["//go:build" "// +build"])

(defn- constraint-line?
  "True when the trimmed `line` opens a Go build constraint."
  [line]
  (boolean (some #(str/starts-with? line %) constraint-prefixes)))

(defn- package-clause?
  "True when the trimmed `line` is the package clause, which ends the header."
  [line]
  (or (= line "package") (str/starts-with? line "package ")))

(defn constraint
  "The first build-constraint line of Go `source`, trimmed, or nil.

   Only the header counts: lines before the package clause. A constraint
   after `package` is an ordinary comment to the Go toolchain."
  [source]
  (->> (str/split-lines (str source))
       (map str/trim)
       (take-while (complement package-clause?))
       (filter constraint-line?)
       first))

(defn go-file?
  "True when `file` names a Go source file."
  [file]
  (str/ends-with? (str file) ".go"))

(defn constrained-answer
  "The keys a zero-row re-index answer carries when Go `file` (whose text is
   `source`) holds a build constraint: the write is ok, nothing was verified,
   and the note names the constraint. nil for a non-Go file or a Go file with
   no constraint, so the caller keeps its error."
  [file source]
  (when (go-file? file)
    (when-let [line (constraint source)]
      {:ok?        true
       :verified?  false
       :reason     :build-constrained
       :constraint line
       :note       (str file " carries the build constraint `" line "`. The Go"
                        " front end reads the module's default build, which"
                        " leaves this file out, so no rows were indexed for it."
                        " The write landed; its declarations are not resolvable"
                        " by qn.")})))

(def ConstrainedAnswer
  "The keys a zero-row answer carries for a build-constrained Go file."
  [:map
   [:ok? [:= true]]
   [:verified? [:= false]]
   [:reason [:= :build-constrained]]
   [:constraint :string]
   [:note :string]])

(def ^:private GoSource
  "Go source text; generates headers with and without a constraint."
  [:string {:gen/elements ["//go:build integration\n\npackage p\n"
                           "// +build e2e\npackage p\n"
                           "package p\n//go:build late\n"
                           "package p\n"
                           ""]}])

(m/=> constraint [:=> [:cat [:maybe GoSource]] [:maybe :string]])

(m/=> go-file? [:=> [:cat :any] :boolean])

(m/=> constrained-answer [:=> [:cat :any [:maybe GoSource]] [:maybe ConstrainedAnswer]])
