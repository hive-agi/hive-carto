(ns hive-carto.cartography.types.candidate
  "Normalization: whatever a tier holds -> TypeCandidate.

   Two producers, because the tiers hold different things and neither can be
   asked to look like the other:

     `row->candidate`     a carto index row. Cross-tier and cheap; carries no
                          source, so a notation that is only visible in the
                          form is invisible here.
     `source->candidates` the text of one file, read into top-level forms.
                          Clojure tier only, costs a read, and sees every form
                          INCLUDING the ones the index holds no entry for.

   Pure: `source->candidates` takes text, never a path."
  (:require [clojure.string :as str]
            [hive-carto.cartography.source-forms :as sf]
            [hive-carto.cartography.verify.proofs :as proofs]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ^:private ext->lang
  "File extension -> the lang tag a candidate carries. Unlisted extensions
   answer nil rather than a guess."
  {"clj"   "clj"   "cljc" "cljc" "cljs" "cljs" "cljd" "cljd"
   "cljel" "cljel" "cljr" "cljr" "bb"   "bb"   "lpy"  "lpy"
   "cljrs" "cljrs" "cljw" "cljw" "edn"  "edn"
   "ts"    "ts"    "tsx"  "tsx"  "js"   "js"   "jsx"  "jsx"
   "go"    "go"    "rs"   "rs"   "py"   "py"   "rb"   "rb"
   "java"  "java"  "ex"   "ex"   "exs"  "exs"  "elm"  "elm"
   "hs"    "hs"    "ml"   "ml"   "scala" "scala" "kt"  "kt"
   "c"     "c"     "h"    "c"    "cpp"  "cpp"  "hpp"  "cpp"})

(defn lang-of
  "Absolute or relative path -> lang tag, or nil when the extension is not one
   carto names. Pure."
  [file]
  (when (string? file)
    (let [i (str/last-index-of file ".")]
      (when (and i (< (inc i) (count file)))
        (get ext->lang (str/lower-case (subs file (inc i))))))))

(defn qn-ns
  "\"ns/name\" -> \"ns\", or nil when the qn carries no namespace. Splits
   through `symbol`, i.e. by Clojure's own reading, so `a/b/c` splits at the
   FIRST slash and `acme.core//` is the fn named `/`. Pure."
  [qn]
  (when-not (str/blank? qn)
    (namespace (symbol qn))))

(defn qn-name
  "\"ns/name\" -> \"name\", or the whole string when it carries no namespace.
   Pure."
  [qn]
  (when-not (str/blank? qn)
    (let [s (symbol qn)]
      (or (name s) qn))))

(defn form-symbols
  "Distinct symbols appearing anywhere inside `form`, as sorted strings,
   excluding the head, the symbol the form defines, and reader artifacts.
   Pure.

   `quote` is excluded because the reader mints it: `':none` inside a type
   alias reads as `(quote :none)`, which would report every enumerated literal
   as a reference to a type named quote.

   A cheap COMPOSITION signal, not a resolver: nothing here decides whether a
   symbol names a type, only that this form mentions it. A dialect that can
   resolve better should."
  [form]
  (let [artifacts '#{quote clojure.core/unquote clojure.core/unquote-splicing
                     var deref fn*}
        skip (into artifacts (remove nil?)
                   [(when (seq? form) (first form))
                    (when (seq? form) (second form))])]
    (->> (tree-seq coll? seq form)
         (filter symbol?)
         (remove skip)
         (map str)
         distinct
         sort
         vec)))

(defn row->candidate
  "A carto index row -> TypeCandidate. Pure.

   `:type` is the row's form-type. The polyglot tier stores its engine label
   lowercased as the form-type, so it is offered under BOTH :form-type and
   :label and a dialect may read whichever it declares against."
  [{:keys [qn file line type visibility] :as row}]
  (cond-> {:qn        qn
           :name      (qn-name qn)
           :ns        (qn-ns qn)
           :form-type type
           :label     (:label row)
           :lang      (or (:lang row) (lang-of file))
           :file      file
           :line      (when (int? line) line)}
    visibility (assoc :visibility visibility)))

(def decl-name-keys
  "Where a foreign tier's parsed declaration spells its name. The tiers do
   not share a key: Go, Zig, Rust and Elm say `:name`, Python `:py/name`.
   Read in this order and the first string wins."
  [:name :py/name])

(defn decl-name
  "The name a foreign declaration value carries, or nil. Pure."
  [decl]
  (when (map? decl)
    (some #(let [v (get decl %)] (when (string? v) v)) decl-name-keys)))

(defn module-of
  "The module half of a foreign qn: the declaration's own `:module` when the
   tier states one, else the file's basename without its extension. Pure."
  [decl file]
  (or (when (map? decl) (let [m (:module decl)] (when (string? m) m)))
      (when (string? file)
        (let [base (subs file (inc (or (str/last-index-of file "/") -1)))
              dot  (str/last-index-of base ".")]
          (if (and dot (pos? dot)) (subs base 0 dot) base)))))

(defn decl->candidate
  "A foreign tier's parsed declaration, plus the facts its tier stated about
   it, -> TypeCandidate. Pure.

   `contract` and `provable` are what the source leg already asked the tier
   for; they ride on the candidate so the dialect chain stays free of I/O.
   A declaration with no name answers nil: a dialect could file no fact
   under it."
  [{:keys [file lang]} decl contract provable]
  (when-let [nm (decl-name decl)]
    (let [id (when (string? (:id decl)) (:id decl))
          qn (or id (str (module-of decl file) "/" nm))]
      (cond-> {:qn        qn
               :name      nm
               :ns        (qn-ns qn)
               :form-type "decl"
               :lang      (or lang (lang-of file))
               :file      file
               :line      (let [l (or (:line decl) (:py/line decl))] (when (int? l) l))
               :form      decl}
        (map? contract) (assoc :contract contract)
        (map? provable) (assoc :provable provable)))))

(defn with-proof
  "Attach to candidate `c` the artifact reference discharging its foreign
   law, when `proofs` (law-id -> artifact-ref) holds one. Pure; nil stays
   nil."
  [c proofs]
  (if-let [ref (when (and (string? (:lang c)) (string? (:qn c)))
                 (get proofs (proofs/foreign-law-id (:lang c) (:qn c))))]
    (assoc c :proof ref)
    c))

(defn- head-of
  "Head symbol of a top-level form, or nil when it is not a list starting with
   a symbol. Pure."
  [form]
  (when (and (seq? form) (symbol? (first form)))
    (first form)))

(defn- subject-symbol
  "The symbol a definition form names — its second element — or nil. Metadata
   on the symbol is preserved by `str`, so `^:no-check a.b/c` reads as
   \"a.b/c\". Pure."
  [form]
  (let [s (second form)]
    (when (symbol? s) s)))

(defn form->candidate
  "One top-level form -> TypeCandidate, or nil when the form names nothing.
   Pure.

   A form whose subject symbol is ALREADY qualified keeps that qn: an
   annotation may name a var in another namespace, and rewriting it under the
   annotating ns would attribute the fact to the wrong subject."
  [{:keys [ns file lang]} form]
  (when-let [head (head-of form)]
    (let [sym  (subject-symbol form)
          nm   (some-> sym str)
          qual (and nm (str/includes? nm "/"))]
      {:qn        (cond qual nm
                        (and nm ns) (str ns "/" nm)
                        :else nil)
       :name      (if qual (qn-name nm) nm)
       :ns        (if qual (qn-ns nm) ns)
       :form-type (name head)
       :head-ns   (namespace head)
       :lang      lang
       :file      file
       :line      (:line (meta form))
       :form      form})))

(defn source->candidates
  "File text -> candidates for every top-level form that names something.
   Pure; never throws on unreadable source (`read-forms` returns what it read
   before the error).

   `features` selects reader-conditional branches; ABSENT means the reader's
   own default set, which is not the same as an empty one — passing nil
   through would read a .cljc file under no features at all.

   The `(ns ...)` form supplies the namespace for every later form and is not
   itself a candidate: it declares no type in any dialect."
  [{:keys [file features]} source]
  (let [forms (if features
                (sf/read-forms source features)
                (sf/read-forms source))
        lang  (lang-of file)
        ns-nm (some (fn [f]
                      (when (and (seq? f) (= 'ns (first f)) (symbol? (second f)))
                        (str (second f))))
                    forms)]
    (into []
          (comp (remove #(and (seq? %) (= 'ns (first %))))
                (keep #(form->candidate {:ns ns-nm :file file :lang lang} %)))
          forms)))
