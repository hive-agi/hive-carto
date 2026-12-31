(ns hive-carto.artisan.carto.apply.propagation.source-roots
  "Why a re-index found zero rows for a written file.

   A scan only reads a scope's source roots (deps.edn :paths, alias
   :extra-paths, declared :carto :source-roots, src/test/dev). A file outside
   every one of them is never indexed, so zero rows there is the expected
   answer for a write that landed, not a failed scan. Zero rows for a file
   inside a root is a real failure."
  (:require [clojure.java.io :as io]
            [malli.core :as m]))

(defn- canonical
  "Absolute, normalized path of `p` as a java.nio Path."
  [p]
  (.normalize (.toAbsolutePath (.toPath (io/file (str p))))))

(defn under-root?
  "True when `file` is `root` or lies beneath it, compared by path segment, so
   /p/srcx is not under /p/src. Pure path arithmetic; touches no disk."
  [file root]
  (.startsWith ^java.nio.file.Path (canonical file) ^java.nio.file.Path (canonical root)))

(defn zero-row-reason
  "Classify a zero-row re-index of `file` against the scope's `roots`:

     :outside-source-roots  no root holds the file; no scan would index it
     :no-rows-in-root       a root holds it and the scan still left no row
     :roots-unknown         the roots could not be resolved, so no claim"
  [file roots]
  (cond
    (empty? roots)                        :roots-unknown
    (some #(under-root? file %) roots)    :no-rows-in-root
    :else                                 :outside-source-roots))

(defn outside-answer
  "The keys a zero-row re-index answer carries when `file` lies outside every
   one of `roots`: the write is ok, nothing was verified, and the note says
   why. nil when a root holds the file or the roots are unknown, so the
   caller keeps its error."
  [file roots]
  (when (= :outside-source-roots (zero-row-reason file roots))
    {:ok?       true
     :verified? false
     :reason    :outside-source-roots
     :note      (str file " lies outside every source root of its scope ("
                     (count roots) " root(s)), so no scan indexes it. The write"
                     " landed; its declarations are not resolvable by qn until"
                     " the file is under a root.")}))

(def ^:private PathStr
  "An absolute path; generated under a small tree so prefixes collide."
  [:string {:gen/elements ["/p/src" "/p/srcx" "/p/src/a.clj" "/p/test/b.clj"
                           "/p/dev" "/q/src/c.clj" "/p"]}])

(def ZeroRowReason
  [:enum :outside-source-roots :no-rows-in-root :roots-unknown])

(def OutsideAnswer
  [:map
   [:ok? [:= true]]
   [:verified? [:= false]]
   [:reason [:= :outside-source-roots]]
   [:note :string]])

(m/=> under-root? [:=> [:cat PathStr PathStr] :boolean])

(m/=> zero-row-reason [:=> [:cat PathStr [:maybe [:sequential PathStr]]] ZeroRowReason])

(m/=> outside-answer [:=> [:cat PathStr [:maybe [:sequential PathStr]]] [:maybe OutsideAnswer]])
