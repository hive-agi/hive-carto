;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.pattern-source
  "Structural patterns as SOURCE TEXT. `parse-source-pattern` reads Clojure
   source into pattern data; `emit-source-pattern` renders pattern data back
   to source. Reader syntax is kept as the `reader-forms` it was written
   with; nothing is read, resolved or evaluated.

   Pure. MCP handlers parse here; `structural-search/match-pattern`, the
   rewrite engine and data recipes take the data, in which a string is
   always a string literal."
  (:require [clojure.string :as str]
            [rewrite-clj.zip :as z]
            [rewrite-clj.node :as n]))

;; =============================================================================
;; Reader forms — the pattern-data spelling of reader syntax
;; =============================================================================

(def reader-forms
  "Reserved list heads that spell READER SYNTAX in pattern data, each keyed to
   the rewrite-clj node tag it stands for. CLOSED, like
   `structural-search/matcher-preds`: `parse-source-pattern` produces exactly
   these, `structural-search/match-pattern` matches each ONLY against its own
   node, and `emit-source-pattern` renders each back to its syntax.

     (?reader-fn f %)          #(f %)
     (?reader-quote x)         'x
     (?reader-deref x)         @x
     (?reader-var x)           #'x
     (?reader-meta m x)        ^m x
     (?reader-regex \"a+\")     #\"a+\"   (the regex source text, unescaped)"
  {'?reader-fn    :fn
   '?reader-quote :quote
   '?reader-deref :deref
   '?reader-var   :var
   '?reader-meta  :meta
   '?reader-regex :regex})

(defn reader-form?
  "True for `(?reader-… …)`: a pattern element spelling reader syntax."
  [x]
  (and (seq? x)
       (seq x)
       (contains? reader-forms (first x))))

(defn- capture-symbol?
  "True for a `?name` pattern variable: a capture or a `?&` segment."
  [x]
  (and (symbol? x)
       (let [n (name x)]
         (and (> (count n) 1)
              (str/starts-with? n "?")))))

;; =============================================================================
;; Parse — source text -> pattern data
;; =============================================================================

(def ^:private refused-reader-syntax
  "Node tags a source pattern refuses, with the name its refusal gives them."
  {:reader-macro     "reader conditional or tagged literal (#?, #?@, #inst ...)"
   :eval             "read-eval (#=)"
   :syntax-quote     "syntax-quote (`)"
   :unquote          "unquote (~)"
   :unquote-splicing "unquote-splicing (~@)"})

(defn- pattern-refusal
  "The ex-info a source pattern is refused with: the message names `what` the
   syntax is and quotes the offending text."
  [loc what]
  (let [text (z/string loc)]
    (ex-info (str "Unsupported in a structural pattern: " what " in " (pr-str text))
             {:reason :pattern/unsupported-syntax
              :syntax what
              :source text})))

(defn- live-children
  "Child zlocs of `loc` that carry a form. Zipper navigation skips whitespace
   and comments; `#_` discarded forms are dropped here."
  [loc]
  (->> (z/down loc)
       (iterate z/right)
       (take-while some?)
       (remove #(= :uneval (z/tag %)))))

(defn- auto-resolved?
  "True for a keyword (`::k`) or a namespaced-map qualifier (`#::{…}`) that
   the reader resolves against the current namespace."
  [loc]
  (boolean (:auto-resolved? (z/node loc))))

(defn- distinct-or-refuse
  "`xs` when its elements are distinct, else a refusal (a duplicated map key or
   set element, which the Clojure reader rejects too)."
  [loc xs]
  (if (= (count xs) (count (distinct xs)))
    xs
    (throw (pattern-refusal loc "duplicate map key or set element"))))

(defn- pattern-map
  "Pattern map from the parsed children `xs` of the map zloc `loc`, each key
   passed through `key-fn`. An odd count or a duplicated key is refused."
  [loc xs key-fn]
  (when (odd? (count xs))
    (throw (pattern-refusal loc "map with an odd number of forms")))
  (let [entries (mapv (fn [[k v]] [(key-fn k) v]) (partition 2 xs))]
    (distinct-or-refuse loc (map first entries))
    (into {} entries)))

(defn- unqualify-variable
  "Undo a namespaced map's qualification of a pattern variable key: rewrite-clj
   qualifies SYMBOL keys (`#:a{?k 1}` keys `a/?k`), and a variable keeps its
   bare name."
  [k]
  (let [bare (when (and (symbol? k) (namespace k)) (symbol (name k)))]
    (if (and bare (or (capture-symbol? bare) (contains? '#{_ _&} bare)))
      bare
      k)))

(defn- reader-node-pattern
  "Pattern data for one rewrite-clj node. Reader syntax becomes its
   `reader-forms` element, a namespaced map its qualified map, and `#_`
   discarded children are dropped. Refuses (`pattern-refusal`) every tag in
   `refused-reader-syntax`, auto-resolved keywords and namespaced maps, and a
   node kind it does not know."
  [loc]
  (let [tag  (z/tag loc)
        kids (fn [] (mapv reader-node-pattern (live-children loc)))]
    (when-let [what (get refused-reader-syntax tag)]
      (throw (pattern-refusal loc what)))
    (case tag
      :list           (apply list (kids))
      :vector         (kids)
      :set            (set (distinct-or-refuse loc (kids)))
      :map            (pattern-map loc (kids) identity)
      :namespaced-map (let [qualifier (z/down loc)
                            inner     (z/right qualifier)]
                        (when (auto-resolved? qualifier)
                          (throw (pattern-refusal loc "auto-resolved namespaced map (#::)")))
                        (pattern-map inner
                                     (mapv reader-node-pattern (live-children inner))
                                     unqualify-variable))
      :fn             (apply list '?reader-fn (kids))
      :quote          (apply list '?reader-quote (kids))
      :deref          (apply list '?reader-deref (kids))
      :var            (apply list '?reader-var (kids))
      (:meta :meta*)  (apply list '?reader-meta (kids))
      :regex          (list '?reader-regex (:pattern (z/node loc)))
      (:token :multi-line)
      (if (auto-resolved? loc)
        (throw (pattern-refusal loc "auto-resolved keyword (::)"))
        (z/sexpr loc))
      (throw (pattern-refusal loc (str "reader node " tag))))))

(defn parse-source-pattern
  "Parse Clojure SOURCE TEXT into pattern data, keeping reader syntax as the
   `reader-forms` it was written with: `#(inc %)` parses to
   `(?reader-fn inc %)`, never to `(fn* [p1__#] …)` with gensym parameters.
   rewrite-clj does the parsing; nothing is read, resolved or evaluated.

   The text must hold exactly ONE live form (comments and `#_` discards are
   ignored). Refused with an ex-info whose :reason names the case and whose
   message an MCP handler can report as is:
   - empty text, or text holding several forms;
   - reader conditionals and tagged literals (`#?`, `#?@`, `#inst`);
   - read-eval (`#=`), syntax-quote, unquote and unquote-splicing;
   - auto-resolved keywords and namespaced maps (`::k`, `#::{…}`);
   - a map with an odd form count, a duplicated map key or set element.
   A namespaced map parses to its qualified map (`#:a{:b 1}` -> `{:a/b 1}`).
   Unbalanced text fails with rewrite-clj's parse error.

   Data that is not a string passes through unchanged: a pattern built in
   Clojure is already parsed. `emit-source-pattern` is the inverse."
  [text]
  (if (string? text)
    (let [forms (vec (live-children (z/of-string* text)))]
      (case (count forms)
        0 (throw (ex-info "Empty structural pattern: the text holds no form"
                          {:reason :pattern/empty :source text}))
        1 (reader-node-pattern (first forms))
        (throw (ex-info (str "A structural pattern is ONE form; the text holds "
                             (count forms) ": "
                             (str/join ", " (map #(pr-str (z/string %)) forms)))
                        {:reason :pattern/several-forms :source text}))))
    text))

;; =============================================================================
;; Emit — pattern data -> source text
;; =============================================================================

(defn- malformed-reader-form
  "The ex-info for a reader form whose argument count its syntax cannot carry."
  [form]
  (ex-info (str "Malformed reader form: " (pr-str form))
           {:reason :pattern/malformed-reader-form :form form}))

(defn emit-source-pattern
  "Render pattern data as Clojure source text: the inverse of
   `parse-source-pattern`.

   Reader forms render as their syntax (`(?reader-fn inc %)` -> `#(inc %)`,
   `(?reader-quote k)` -> `'k`, `(?reader-meta m x)` -> `^m x`, …); every
   other value prints exactly as `pr-str` prints it, a map as `{k v, k v}`.
   It is the inverse up to VALUE, not token: the template's literals print
   normalised. Numbers print canonically (`0x1F` -> `31`, `1e3` -> `1000.0`),
   a namespaced map as a plain qualified map (`#:a{:b 1}` -> `{:a/b 1}`), map
   and set entries in hash order, comments and `#_` discards are gone, and a
   multi-line string prints on one line with `\\n` escapes. Captured text, by
   contrast, is spliced verbatim through :capture-text.
   A reader form with the wrong argument count throws ex-info with
   :reason :pattern/malformed-reader-form.

   opts:
   - :capture-text (fn [capture-sym in-reader-fn?] text): every `?capture`
     symbol renders as the text it returns; `in-reader-fn?` is true inside a
     `(?reader-fn …)`, or throughout when :reader-fn? is set. Without it a
     capture prints as itself.
   - :reader-fn?: the rendered text lands inside a `#()` the pattern does not
     own.

   Pure. (emit-source-pattern '(map (?reader-fn str %) ?xs))
   ;; => \"(map #(str %) ?xs)\""
  ([pattern] (emit-source-pattern pattern nil))
  ([pattern {:keys [capture-text reader-fn?]}]
   (letfn [(emit-all [forms in-fn?]
             (str/join " " (map #(emit % in-fn?) forms)))
           (emit-prefixed [prefix form args in-fn?]
             (if (= 1 (count args))
               (str prefix (emit (first args) in-fn?))
               (throw (malformed-reader-form form))))
           (emit-reader [[head & args :as form] in-fn?]
             (case head
               ?reader-fn    (str "#(" (emit-all args true) ")")
               ?reader-quote (emit-prefixed "'" form args in-fn?)
               ?reader-deref (emit-prefixed "@" form args in-fn?)
               ?reader-var   (emit-prefixed "#'" form args in-fn?)
               ?reader-meta  (if (= 2 (count args))
                               (str "^" (emit (first args) in-fn?) " "
                                    (emit (second args) in-fn?))
                               (throw (malformed-reader-form form)))
               ?reader-regex (let [[source] args]
                               (cond
                                 (not= 1 (count args)) (throw (malformed-reader-form form))
                                 (string? source)      (str "#\"" source "\"")
                                 :else                 (emit source in-fn?)))))
           (emit [form in-fn?]
             (cond
               (and capture-text (capture-symbol? form)) (capture-text form in-fn?)
               (reader-form? form) (emit-reader form in-fn?)
               (record? form)      (pr-str form)
               (seq? form)         (str "(" (emit-all form in-fn?) ")")
               (vector? form)      (str "[" (emit-all form in-fn?) "]")
               (map? form)         (str "{"
                                        (str/join ", " (map (fn [[k v]]
                                                              (str (emit k in-fn?) " "
                                                                   (emit v in-fn?)))
                                                            form))
                                        "}")
               (set? form)         (str "#{" (emit-all form in-fn?) "}")
               :else               (pr-str form)))]
     (binding [*print-length* nil
               *print-level*  nil]
       (emit pattern (boolean reader-fn?))))))

(defn emit-source-text
  "Render a template given as SOURCE TEXT, keeping the layout it was written
   with: the inverse of `parse-source-pattern` up to TOKEN, where
   `emit-source-pattern` is the inverse up to value.

   rewrite-clj walks the template's one live form with its whitespace,
   newline and comment nodes intact, and only `?capture` token nodes are
   replaced, by the text :capture-text returns. Line breaks, literals as
   written (`0x1F`, `#:a{:b 1}`, a multi-line string) and reader syntax all
   come through verbatim; comments and `#_` discards OUTSIDE the form are
   dropped, as `parse-source-pattern` ignores them.

   opts:
   - :capture-text, :reader-fn? — as `emit-source-pattern`: every `?capture`
     renders as (capture-text capture-sym in-reader-fn?), `in-reader-fn?` true
     inside a `#()` of the template or throughout when :reader-fn? is set.
     Without :capture-text a capture renders as itself.
   - :column — the 1-based column the text lands at. Every continuation line
     of the TEMPLATE is shifted right by (column - 1), so the layout the caller
     wrote, relative to the form's first character, is kept at the site. The
     shift is applied to whitespace nodes before captures are spliced: a
     string literal and captured text are never re-indented.

   Text that is not exactly one live form is refused as `parse-source-pattern`
   refuses it. Pure. (emit-source-text \"(new ?a\\n     ?b)\" {:column 3})
   ;; => \"(new ?a\\n       ?b)\""
  ([text] (emit-source-text text nil))
  ([text {:keys [capture-text reader-fn? column]}]
   (parse-source-pattern text)
   (let [shift  (max 0 (dec (or column 1)))
         ends-line? (fn [node]
                      (or (= :newline (n/tag node))
                          (and (= :comment (n/tag node))
                               (str/ends-with? (n/string node) "\n"))))
         indent (fn indent [node]
                  (if (and (pos? shift) (n/inner? node))
                    (n/replace-children
                     node
                     (mapcat (fn [child]
                               (if (ends-line? child)
                                 [child (n/spaces shift)]
                                 [(indent child)]))
                             (n/children node)))
                    node))
         form   (indent (z/node (first (live-children (z/of-string* text)))))
         root   (z/of-node* form)
         in-fn? (fn [loc]
                  (or (boolean reader-fn?)
                      (boolean (some #(= :fn (z/tag %))
                                     (take-while some? (iterate z/up (z/up loc)))))))
         capture-loc? (fn [loc]
                        (and (= :token (z/tag loc))
                             (capture-symbol? (z/sexpr loc))))]
     (if-not capture-text
       (z/root-string root)
       (z/root-string
        (z/postwalk root
                    capture-loc?
                    (fn [loc]
                      (let [sym (z/sexpr loc)]
                        (z/replace loc (n/token-node sym (capture-text sym (in-fn? loc))))))))))))
