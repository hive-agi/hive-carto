;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query.load-guard
  "PURE: the FAIL-CLOSED half of `ns-facts`. `ns-facts` maps the load calls it
   recognises to literal namespaces; this namespace decides when a file holds
   a load it cannot map, so `impact-tests` treats the file as a dynamic loader
   (over-selection) instead of answering a silently short list.

   It does not enumerate load spellings. It walks EVERY symbol of the file,
   quoted data and both reader-conditional branches included, and fails
   closed on any symbol that names a core load fn in a way the literal reader
   does not follow:

     a load fn in another namespace or an alias   (c/require 'x),
                                                  clojure.main/load-script,
                                                  a syntax-quote expansion
     a load fn inside quoted data                 (list 'require ..)
     the var of a load fn                         (#'require 'x)
     a load fn the literal reader has no rule for load-reader, load-script,
                                                  compile
     a host entry point that reaches any var      clojure.java.api.Clojure/var

   It also answers every namespace the file declares (:nses; a file with two
   ns forms declares both) and whether the file enumerates code with no path
   literal (:reads-all?: all-ns, loaded-libs, a file root computed at run
   time), so a gate that walks every source is selected by every change."
  (:require [clojure.string :as str]))

(def ^:private load-names
  "Names of the core fns that load code. resolve is left out: it loads
   nothing, and many libraries name a fn resolve."
  #{"require" "use" "requiring-resolve" "load" "load-file" "load-string" "eval"
    "load-reader" "load-script" "compile" "import"})

(def ^:private unread-names
  "Load fns the literal reader has no rule for: any use is unseen."
  #{"load-reader" "load-script" "compile"})

(def ^:private host-nses
  "Host classes whose static methods reach any var by name."
  #{"Clojure" "clojure.java.api.Clojure"})

(defn- branches
  "The forms of every branch of reader conditional `x`."
  [x]
  (let [bs (take-nth 2 (rest (:form x)))]
    (if (:splicing? x) (mapcat #(when (sequential? %) %) bs) bs)))

(defn- children
  "The subforms of `x`: elements of a collection, branches of a reader
   conditional, nothing for an atom."
  [x]
  (cond (reader-conditional? x) (branches x)
        (map? x)                (mapcat identity x)
        (coll? x)               (seq x)
        :else                   nil))

(defn- quote-form? [x] (and (seq? x) (= 'quote (first x))))

(defn- walk
  "[form quoted?] for every subform of `forms`, `quoted?` true under a quote."
  [forms]
  (tree-seq (fn [[x _]] (some? (children x)))
            (fn [[x q?]] (let [q? (or q? (quote-form? x))] (map #(vector % q?) (children x))))
            [forms false]))

(defn- load-sym?
  "True for a symbol named like a core load fn."
  [s]
  (and (symbol? s) (contains? load-names (name s))))

(defn- unseen-symbol?
  "True when symbol `s` (inside a quote when `q?`) names a load the literal
   reader cannot follow."
  [s q?]
  (and (symbol? s)
       (or (and (load-sym? s) (or q? (not (contains? #{nil "clojure.core"} (namespace s)))))
           (and (nil? (namespace s)) (contains? unread-names (name s)))
           (and (contains? host-nses (namespace s)) (= "var" (name s))))))

(defn- var-of-load?
  "True for (var f) of a load fn f: #'require."
  [x]
  (and (seq? x) (= 'var (first x)) (load-sym? (second x))))

(defn unseen-load?
  "PURE. True when top-level `forms` hold a load the literal reader of
   `ns-facts` cannot map to a namespace (see the namespace docstring)."
  [forms]
  (boolean (some (fn [[x q?]] (or (unseen-symbol? x q?) (var-of-load? x))) (walk forms))))

(defn declared-nses
  "PURE. Every namespace `forms` declare with a literal (ns n ..) or
   (in-ns 'n), reader-conditional branches included, distinct, in file
   order."
  [forms]
  (into [] (comp (filter #(and (seq? %) (contains? '#{ns in-ns clojure.core/in-ns} (first %))))
                 (keep #(let [x (second %) n (if (quote-form? x) (second x) x)]
                          (when (symbol? n) (str n))))
                 (distinct))
        (map first (walk forms))))

(def ^:private enum-heads
  "Calls that enumerate every loaded namespace."
  #{"all-ns" "loaded-libs"})

(def ^:private file-heads
  "Calls that open a file or a directory tree by path."
  #{"file" "file-seq" "File." "java.io.File." "get" "of"})

(defn- file-call?
  "True for a call that opens a path: io/file, file-seq, (File. ..),
   Paths/get, Path/of."
  [x]
  (and (seq? x) (symbol? (first x))
       (let [h (first x) n (name h) ns (namespace h)]
         (and (contains? file-heads n)
              (case n
                "file"     (contains? #{"io" "clojure.java.io"} ns)
                ("get" "of") (contains? #{"Paths" "java.nio.file.Paths" "Path" "java.nio.file.Path"} ns)
                true)))))

(defn- computed-root?
  "True for a path-opening call none of whose arguments is a string literal
   or another path-opening call: its root is computed at run time, so it may
   walk any tree."
  [x]
  (and (file-call? x)
       (let [args (rest x)]
         (and (seq args) (not-any? #(or (string? %) (file-call? %)) args)))))

(defn- user-dir? [x]
  (and (seq? x) (contains? #{'System/getProperty 'java.lang.System/getProperty} (first x))
       (= "user.dir" (second x))))

(defn reads-all?
  "PURE. True when `forms` enumerate code with no path literal to bound it:
   all-ns, loaded-libs, the user.dir property, or a path-opening call whose
   root is computed. Quoted data is skipped."
  [forms]
  (boolean (some (fn [[x q?]]
                   (and (not q?)
                        (or (and (seq? x) (symbol? (first x)) (contains? enum-heads (name (first x))))
                            (and (symbol? x) (nil? (namespace x)) (contains? enum-heads (name x)))
                            (user-dir? x)
                            (computed-root? x))))
                 (walk forms))))

(defn opens-files?
  "PURE. True when `forms` open a path (io/file, file-seq, File., Paths/get,
   Path/of) outside quoted data: their path literals may name a tree they
   read as data."
  [forms]
  (boolean (some (fn [[x q?]] (and (not q?) (file-call? x))) (walk forms))))

(defn merge-guard
  "PURE. `facts` of `forms` with the fail-closed verdicts: :nses,
   :reads-all?, :opens-files?, and :dynamic? set when a load is unseen."
  [facts forms]
  (-> facts
      (assoc :nses (declared-nses forms) :reads-all? (reads-all? forms)
             :opens-files? (opens-files? forms))
      (update :dynamic? #(or (boolean %) (unseen-load? forms)))))
