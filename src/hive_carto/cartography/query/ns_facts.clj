;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query.ns-facts
  "PURE: one Clojure source text -> the facts `carto impact-tests` reads about
   it, in ONE read of the text (no evaluation, reader conditionals kept with
   BOTH branches):

     :ns        the namespace the file declares: (ns x ...) or (in-ns 'x),
                unquoted. nil when no declaration reads.
     :requires  every namespace it loads: the ns form's :require, :use,
                :require-macros and :use-macros clauses, including clauses
                inside a whole-clause #? or #?@, and the quoted-symbol
                targets of require, use, requiring-resolve and resolve calls
                ANYWHERE in the file.
     :imports   every fully qualified class an :import clause or an import
                call names.
     :classes   every class the file defines: :gen-class (its :name, else
                the munged ns), gen-class :name, defrecord, deftype,
                definterface, defprotocol.
     :loads     the string paths of load calls.
     :dynamic?  true when a load call's target is NOT a literal (the file can
                load a namespace the selector cannot name), or the reader
                stopped before the end (:partial? true), so part of the file
                was never seen."
  (:require [clojure.string :as str]
            [hive-carto.cartography.query.load-guard :as lg]))

(def ^:private resolver
  "A reader resolver that resolves nothing: `::kw`, `::alias/kw` and syntax
   quote read without a live namespace."
  (reify clojure.lang.LispReader$Resolver
    (currentNS [_] 'user)
    (resolveClass [_ _] nil)
    (resolveAlias [_ s] s)
    (resolveVar [_ _] nil)))

(defn read-forms
  "PURE. {:forms [form ..] :partial? bool}: the top-level forms of `source`,
   reader conditionals preserved, nothing evaluated. :partial? is true when
   the reader stopped on an error before the end of the text."
  [source]
  (binding [*read-eval* false
            *default-data-reader-fn* (fn [_ v] v)
            *reader-resolver* resolver]
    (let [rdr (java.io.PushbackReader. (java.io.StringReader. (str source)))]
      (loop [acc []]
        (let [f (try (read {:read-cond :preserve :eof ::eof} rdr)
                     (catch Throwable _ ::error))]
          (case f
            ::eof   {:forms acc :partial? false}
            ::error {:forms acc :partial? true}
            (recur (conj acc f))))))))

(defn rc-branches
  "PURE. The forms of every branch of reader conditional `x`; a splicing #?@
   branch contributes its elements."
  [x]
  (let [bs (take-nth 2 (rest (:form x)))]
    (if (:splicing? x) (mapcat #(when (sequential? %) %) bs) bs)))

(defn- expand-rc
  "PURE. `xs` with every reader conditional replaced by its branch forms,
   recursively."
  [xs]
  (mapcat (fn [x] (if (reader-conditional? x) (expand-rc (rc-branches x)) [x])) xs))

(defn- quote-form?
  "True for (quote x). Pure."
  [x]
  (and (seq? x) (= 'quote (first x)) (= 2 (count x))))

(defn unquote-ns
  "A namespace name with a reader quote taken off: \"(quote a.b)\" and
   \"'a.b\" are \"a.b\". nil stays nil. Pure."
  [s]
  (when s
    (let [s (str s)]
      (or (second (re-matches #"\(quote\s+(\S+)\)" s))
          (second (re-matches #"'(\S+)" s))
          s))))

(declare libspec-nses)

(defn- prefixed
  "PURE. The namespaces of prefix list `prefix` over `libs`."
  [prefix libs]
  (map #(str prefix "." %) (mapcat libspec-nses libs)))

(defn- vector-libspec
  "PURE. A vector libspec: [lib & opts] (opts start with a keyword), a
   [prefix lib ..] prefix list, or a [\"js-module\" & opts] that names none."
  [[h & opts :as x]]
  (cond
    (string? h)                                []
    (not (symbol? h))                          (mapcat libspec-nses x)
    (or (empty? opts) (keyword? (first opts))) [(str h)]
    :else                                      (prefixed h opts)))

(defn- seq-libspec
  "PURE. A list libspec: a (prefix lib ..) prefix list."
  [[h & libs :as x]]
  (if (symbol? h) (prefixed h libs) (mapcat libspec-nses x)))

(defn libspec-nses
  "PURE. Every namespace a :require/:use clause body element names: a bare
   symbol, a [lib & opts] libspec, a [prefix lib ..] or (prefix lib ..) prefix
   list, and BOTH branches of a reader conditional. A string lib (a JS module)
   names no namespace."
  [x]
  (cond
    (reader-conditional? x) (mapcat libspec-nses (rc-branches x))
    (symbol? x)             [(str x)]
    (vector? x)             (vector-libspec x)
    (seq? x)                (seq-libspec x)
    :else                   []))

(defn import-classes
  "PURE. The fully qualified classes an :import element names: pkg.Class,
   [pkg A B] or (pkg A B), reader conditionals expanded."
  [x]
  (cond
    (reader-conditional? x) (mapcat import-classes (rc-branches x))
    (symbol? x)             [(str x)]
    (sequential? x)         (let [[p & cs] x]
                              (when (symbol? p) (map #(str p "." %) (filter symbol? cs))))
    :else                   []))

(def ^:private require-heads
  "The ns-form clauses that load namespaces."
  #{:require :use :require-macros :use-macros})

(defn- option
  "PURE. The value of keyword option `k` in a flat option list, or nil."
  [k opts]
  (some (fn [[a b]] (when (= k a) b)) (partition 2 opts)))

(defn- munged
  "The JVM package name of namespace `n`: dashes become underscores. Pure."
  [n]
  (str/replace (str n) "-" "_"))

(defn- clause-facts
  "PURE. The facts one ns-form clause of namespace `n` contributes."
  [n [h & body]]
  (cond
    (require-heads h) {:requires (mapcat libspec-nses body)}
    (= :import h)     {:imports (mapcat import-classes body)}
    (= :gen-class h)  {:classes [(str (or (option :name body) (munged n)))]}
    :else             nil))

(defn- ns-decl?
  "True for an (ns ..) or (in-ns ..) form. Pure."
  [f]
  (and (seq? f) (contains? '#{ns in-ns clojure.core/in-ns} (first f))))

(defn- decl-name
  "PURE. The namespace an ns or in-ns form declares, unquoted; nil when it is
   not a literal."
  [f]
  (let [x (second f)
        n (if (quote-form? x) (second x) x)]
    (when (symbol? n) (str n))))

(defn- resolve-arg
  "PURE. A requiring-resolve/resolve target: 'ns/var names ns, an
   unqualified quoted symbol names none, anything else is dynamic."
  [a]
  (let [q (when (quote-form? a) (second a))]
    (cond
      (and (symbol? q) (namespace q)) {:requires [(namespace q)]}
      (symbol? q)                     nil
      :else                           {:dynamic? true})))

(defn- require-arg
  "PURE. One require/use argument: a keyword flag, a quoted libspec, or a
   non-literal (dynamic)."
  [a]
  (cond
    (keyword? a)    nil
    (quote-form? a) {:requires (libspec-nses (second a))}
    :else           {:dynamic? true}))

(def ^:private path-key
  "The facts key a literal path of a path-loading fn lands under."
  {"load" :loads "load-file" :load-files})

(defn- path-args
  "PURE. One fact per argument of a path-loading call: a literal string
   under `k`, anything else :dynamic?."
  [k args]
  (map #(if (string? %) {k [%]} {:dynamic? true}) args))

(defn- call-facts
  "PURE. The facts one load call (head named by `h`) with `args` contributes."
  [h args]
  (case h
    ("require" "use")              (map require-arg args)
    ("requiring-resolve" "resolve") (when (seq args) [(resolve-arg (last args))])
    ("load" "load-file")           (path-args (path-key h) args)
    ("load-string" "eval")         [{:dynamic? true}]
    "import"                       (map #(hash-map :imports (import-classes (if (quote-form? %) (second %) %))) args)
    nil))

(def ^:private load-heads
  "The core fns that load or evaluate code. eval and load-string always load
   a name the reader cannot see."
  #{"require" "use" "requiring-resolve" "resolve" "load" "load-file" "import"
    "load-string" "eval"})

(def ^:private class-heads
  #{"defrecord" "deftype" "definterface" "defprotocol"})

(defn- core-name
  "The name of symbol `s` when it is unqualified or clojure.core, else nil.
   Pure."
  [s]
  (when (and (symbol? s) (contains? #{nil "clojure.core"} (namespace s)))
    (name s)))

(defn- core-head
  "The name of `x`'s head when it is an unqualified or clojure.core symbol,
   else nil. Pure."
  [x]
  (when (seq? x) (core-name (first x))))

(def ^:private host-loaders
  "Host entry points that load or evaluate code by a computed name:
   clojure.lang.RT/var, RT/load, Compiler/load, Compiler/eval and kin."
  {#{"RT" "clojure.lang.RT"}             #{"var" "load" "loadResourceScript" "maybeLoadResourceScript"}
   #{"Compiler" "clojure.lang.Compiler"} #{"load" "loadFile" "eval"}})

(defn- host-loader?
  "True for a symbol naming a `host-loaders` entry point. Pure."
  [s]
  (boolean (and (symbol? s) (namespace s)
                (some (fn [[nss names]] (and (nss (namespace s)) (names (name s)))) host-loaders))))

(defn- quoted-symbol-nses
  "PURE. Every namespace the quoted literal `lit` could name when it is handed
   to a load fn used as a value (`(run! require '[a.b c.d])`,
   `(mapv requiring-resolve '[a/x b/y])`, `(apply require '[a.b :as b] [])`):
   its libspec reading, each element's libspec reading, and the namespace of
   every qualified symbol inside it. Over-approximate on purpose: a name no
   file declares selects nothing."
  [lit]
  (concat (libspec-nses lit)
          (when (sequential? lit) (mapcat libspec-nses lit))
          (keep #(when (and (symbol? %) (namespace %)) (namespace %))
                (tree-seq coll? seq lit))))

(defn- load-value?
  "True when element `e` names a load fn as a VALUE: a load-head symbol, its
   var (#'require), or a host loader. Pure."
  [e]
  (or (contains? load-heads (core-name e))
      (host-loader? e)
      (and (seq? e) (= 'var (first e)) (contains? load-heads (core-name (second e))))))

(def ^:private symbol-loaders
  "Load fns whose literal argument is a quoted symbol or libspec."
  #{"require" "use" "requiring-resolve" "resolve" "import"})

(defn- value-dynamic?
  "True when load fns `vs` (named `names`) used as values load a name no
   literal beside them gives: a host loader, eval or load-string, a symbol
   loader with no quoted literal, or a path loader with no string. Pure."
  [vs names quoted strs]
  (boolean
   (or (some host-loader? vs)
       (some #{"eval" "load-string"} names)
       (and (some symbol-loaders names) (empty? quoted))
       (and (some #{"load" "load-file"} names) (empty? strs)))))

(defn- value-load-facts
  "PURE. The facts of collection `x` when a load fn appears in it as a VALUE,
   not as the head of a call. Its literal arguments name what it loads:
   quoted literals for require/use/requiring-resolve/resolve/import, strings
   for load/load-file. With none the load is computed, so the file is
   :dynamic?; eval, load-string and a host loader always are. A local that
   shadows a load fn reads as one: over-selection, never a miss."
  [x]
  (let [elems (cond (seq? x) (rest x) (map? x) (mapcat identity x) :else (seq x))
        vs    (filter load-value? elems)]
    (when (and (seq vs) (not (and (seq? x) (= 'var (first x)))))
      (let [names  (set (keep #(core-name (if (seq? %) (second %) %)) vs))
            quoted (keep #(when (quote-form? %) (second %)) elems)
            strs   (filter string? elems)]
        [(cond-> {:requires (mapcat quoted-symbol-nses quoted)}
           (contains? names "load")      (assoc :loads strs)
           (contains? names "load-file") (assoc :load-files strs)
           (value-dynamic? vs names quoted strs) (assoc :dynamic? true))]))))

(defn- form-facts
  "PURE. The facts one (sub)form of namespace `n` contributes: a load call,
   a host loader call, a class definition, a gen-class call, and a load fn
   used as a value anywhere in it (`value-load-facts`)."
  [n x]
  (let [h (core-head x)]
    (concat
     (cond
       (contains? load-heads h)  (call-facts h (rest x))
       (and (seq? x) (host-loader? (first x))) [{:dynamic? true}]
       (and (contains? class-heads h) (symbol? (second x)))
       [{:classes [(str (munged n) "." (second x))]}]
       (= "gen-class" h)         [{:classes (keep #(some-> % str) [(option :name (rest x))])}]
       :else                     nil)
     (when (coll? x) (value-load-facts x)))))

(def ^:private test-head
  "A head that defines a test or a fixture, in any namespace: deftest (and
   deftest-*), defspec, deftrifecta, use-fixtures."
  #"^(def(test|spec|trifecta).*|use-fixtures)$")

(def ^:private path-literal
  "A string that reads like a repo-relative path: `src`, `test/resources/x.edn`,
   `./dev/`. A test that names one may read that tree as DATA."
  #"^(\./)?[A-Za-z0-9_\-][A-Za-z0-9_.\-]*(/[A-Za-z0-9_.\-]+)*/?$")

(defn- data-facts
  "PURE. What one subform says beyond its loads: whether it defines a test
   (:test-forms?) and the path-like string literals it holds (:paths, the
   boundary keeps the ones that exist)."
  [x]
  (cond
    (string? x) (when (and (< (count x) 256) (re-matches path-literal x)) {:paths [x]})
    (seq? x)    (let [h (first x)]
                  (when (and (symbol? h) (re-matches test-head (name h))) {:test-forms? true}))
    :else       nil))

(defn- subforms
  "Every subform of `form`, reader-conditional branches included and quoted
   data skipped. Pure."
  [form]
  (tree-seq (fn [x] (and (or (coll? x) (reader-conditional? x)) (not (quote-form? x))))
            (fn [x] (if (reader-conditional? x) (rc-branches x) (seq x)))
            form))

(def ^:private empty-facts
  {:requires #{} :imports #{} :classes #{} :loads #{} :dynamic? false})

(defn- fold-facts
  "PURE. `facts` with every map of `parts` merged in."
  [facts parts]
  (reduce (fn [acc p]
            (merge-with (fn [a b] (if (boolean? a) (or a (boolean b)) (into a b))) acc p))
          facts
          (remove nil? parts)))

(defn load-ns
  "PURE. The namespace a `load` path names from namespace `n`, as
   clojure.core/load resolves it: an absolute path from the classpath root, a
   relative one from `n`'s root directory. `(load \"impl\")` in acme.loader is
   acme.impl."
  [n path]
  (let [dir (some-> n munged (str/replace "." "/") (str/replace #"/?[^/]*$" ""))
        p   (if (str/starts-with? path "/") (subs path 1) (str/join "/" (remove str/blank? [dir path])))]
    (-> p (str/replace "/" ".") (str/replace "_" "-"))))

(def ^:private decl-clause-heads
  "Clause heads that mark a form as an ns declaration in another macro's
   clothing: `(acme.testkit/defsuite acme.x-test (:require [acme.mid]))`."
  (into require-heads #{:import :refer-clojure :gen-class :load}))

(defn- macro-decl?
  "True for a first form that declares a namespace through a custom macro: a
   call of a symbol other than ns/in-ns, a symbol second, and an ns-style
   clause after it. Pure."
  [f]
  (and (seq? f) (symbol? (first f)) (not (ns-decl? f)) (symbol? (second f))
       (boolean (some #(and (seq? %) (contains? decl-clause-heads (first %))) (drop 2 f)))))

(defn declaration
  "PURE. How top-level `forms` declare their namespace, every reader
   conditional expanded first (a whole-FILE `#?(:clj (ns a ..) :cljs (ns a
   ..))` declares a):

     {:decl :ns    :name n :forms [ns-form ..]}  (ns n ..), every branch's
     {:decl :in-ns :name n :forms []}            (in-ns 'n)
     {:decl :macro :name n :forms [form] :head h} a custom ns macro as the
                                                  FIRST form; its clauses are
                                                  read, but its expansion may
                                                  load more than they say
     nil                                          nothing declares one"
  [forms]
  (let [xs    (expand-rc forms)
        decls (filter ns-decl? xs)
        mac   (when (macro-decl? (first xs)) (first xs))]
    (cond
      (seq decls) {:decl  (if (= 'ns (first (first decls))) :ns :in-ns)
                   :name  (decl-name (first decls))
                   :forms (filterv #(= 'ns (first %)) decls)}
      mac         {:decl :macro :name (decl-name mac) :forms [mac] :head (first mac)}
      :else       nil)))

(defn source-facts
  "PURE. The facts of one source text (see the namespace docstring). A literal
   load path becomes the namespace it names, so `(in-ns 'a.b) (load \"c\")`
   requires a.c. :decl says how the namespace is declared (:ns, :in-ns,
   :macro or nil). A :macro declaration requires the macro's namespace and is
   :dynamic?: its expansion may load what its clauses do not name. A file
   that declares none answers :ns nil, and the boundary treats it as
   UNDECLARED. :load-files are literal load-file paths, :paths path-like
   strings, :test-forms? whether a test is defined; `load-guard` adds :nses,
   :reads-all? and fails :dynamic? closed on a load it cannot map."
  [source]
  (let [{:keys [forms partial?]} (read-forms source)
        {:keys [decl head] n :name dforms :forms} (declaration forms)
        ns-f  (filter seq? (expand-rc (mapcat #(drop 2 %) dforms)))
        subs* (mapcat subforms forms)
        facts (-> empty-facts
                  (fold-facts (map #(clause-facts n %) ns-f))
                  (fold-facts (mapcat #(form-facts n %) subs*))
                  (fold-facts (keep data-facts subs*)))]
    (-> facts
        (assoc :ns n :decl decl :partial? partial?)
        (update :requires into (keep #(some-> % namespace)) (when (symbol? head) [head]))
        (cond-> (= :macro decl) (assoc :dynamic? true))
        (update :dynamic? #(or % partial?))
        (update :requires into (map #(load-ns n %)) (:loads facts))
        (update :requires #(disj (into #{} (remove (fn [s] (str/starts-with? s ":"))) %) n))
        (lg/merge-guard forms))))
