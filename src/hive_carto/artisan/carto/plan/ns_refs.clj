;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.plan.ns-refs
  "Pure NS-declaration introspection — shared by recipes that read
   source ns forms (extract-namespace, inline-form, prune-requires).

   AST-only: walks parsed forms via rewrite-clj. No IO except
   `parse-source-ns-decl`, which reads a single file and tolerates failure
   with `{:requires []}` fallback.

   Belongs to the `plan/` stratum of the CPPB carto editor."
  (:require [clojure.string :as str]
            [clojure.tools.reader :as tr]
            [clojure.walk :as walk]
            [rewrite-clj.parser :as parser]
            [rewrite-clj.node :as n]
            [rewrite-clj.zip :as z]
            [hive-shape.parse :as sparse]
            [hive-dsl.result :refer [rescue]]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

(defn ns->file-path
  "Convert a namespace string to a source file path relative to project-dir.
   E.g. \"my.ns.bridges\" + \"/home/user/project\" -> \"/home/user/project/src/my/ns/bridges.clj\""
  [ns-str project-dir]
  (let [relative (-> ns-str
                     (str/replace "." "/")
                     (str/replace "-" "_"))]
    (str project-dir "/src/" relative ".clj")))

(defn derive-alias
  "Last segment of a namespace as alias.
   E.g. \"my.ns.bridges\" -> \"bridges\""
  [target-ns]
  (last (str/split target-ns #"\.")))

(defn- strip-private-meta
  "Remove `:private` from the metadata on the def-form NAME at `zloc`, or nil
   when there is none to remove.

   Privacy on a `def` is metadata, not an op symbol — `(def ^:private x …)` has
   no `def-` spelling to swap — so an op-symbol rewrite alone leaves it
   private. Handles the bare `^:private` shorthand, the `^{:private true …}`
   map (keeping every other key), and a stack of metadata nodes
   (`^:dynamic ^:private x`)."
  [zloc]
  (when zloc
    (loop [loc zloc]
      (when (= :meta (z/tag loc))
        (let [mloc (z/down loc)
              m    (try (z/sexpr mloc) (catch Exception _ ::unreadable))
              vloc (z/right mloc)]
          (cond
            (= :private m)
            (z/replace loc (z/node vloc))

            (and (map? m) (contains? m :private))
            (let [m' (dissoc m :private)]
              (if (empty? m')
                (z/replace loc (z/node vloc))
                (z/replace mloc (z/node (z/of-string (pr-str m'))))))

            ;; not the private one — look under it for a nested metadata node
            :else (recur vloc)))))))

(defn publicize-form
  "Replace a private top-level def-form with its public variant via AST swap.
   E.g. \"(defn- foo …)\" -> \"(defn foo …)\", \"(def ^:private x 1)\" ->
   \"(def x 1)\".

   Privacy is spelled two ways and BOTH must be undone. A moved form is
   referenced from its old namespace by the alias shim
   `(def ^:private x target-ns/x)`; a target var that is still private cannot
   be resolved through that qualified symbol at all, so the source file stops
   loading. Promoting the target is what makes the shim legal — the same
   reason `defn-` was already promoted.

   AST migration: rewrites only the
   top-level def-symbol when it is `defn-` or `defmacro-`, and only the
   metadata on the top-level name. Nested forms (e.g. a `defn-` inside a
   `let`) are left untouched — top-level-only matches `build-insert-patches`,
   the sole caller, which always passes the body of one resolved form.
   Returns `form-text` unchanged on parse failure, non-list root, or an
   unrecognized op-symbol with no private metadata."
  [form-text]
  (rescue form-text
    (let [zloc (z/of-string form-text)]
      (if (and zloc (= :list (z/tag zloc)))
        (let [op-zloc (z/down zloc)
              op-sym  (when op-zloc (try (z/sexpr op-zloc) (catch Exception _ nil)))
              swapped (case op-sym
                        defn-     (z/replace op-zloc 'defn)
                        defmacro- (z/replace op-zloc 'defmacro)
                        op-zloc)]
          (if-let [stripped (strip-private-meta (z/right swapped))]
            (z/root-string stripped)
            (z/root-string swapped)))
        form-text))))
(defn ns-tokens
  "Walk all parsed forms in `content` and yield every token sexpr.

   AST primitive shared by extract-ns-refs / collect-used-aliases /
   collect-used-bare-symbols. Multi-form input is supported via
   `parser/parse-string-all` (returns a `:forms` wrapper). Strings,
   keywords, regex literals, and comments are not `:token` nodes and
   are skipped automatically.

   `:quote` subtrees are pruned during traversal — quoted symbols
   like `'foo/bar` are dynamic resolution targets, not real ns refs
. Without this, `(requiring-resolve
   'hive-mcp.crystal.recall/get-buffered-recalls)` would leak
   `hive-mcp.crystal.recall` into extract-ns-refs and produce a
   spurious :require line in extract-namespace output.

   Returns a lazy seq of sexprs (symbols, numbers, chars, etc.).
   Tokens that fail `n/sexpr` (rare reader-edge cases) are skipped."
  [content]
  (let [root (parser/parse-string-all content)
        ;; Drop :quote children at every level — tree-seq still emits
        ;; the parent and other siblings, just not anything *under* a
        ;; quote node.
        children-no-quote (fn [node]
                            (when (n/inner? node)
                              (remove #(= :quote (n/tag %))
                                      (n/children node))))]
    (->> (tree-seq n/inner? children-no-quote root)
         (keep (fn [node]
                 (when (= :token (n/tag node))
                   (rescue nil
                     (n/sexpr node))))))))

(def ^:private ns-prefix-re
  #"[a-zA-Z][a-zA-Z0-9.*_-]*")

(defn ns-prefix-shaped?
  "True when `s` could name a namespace or alias: a leading LETTER, then the
   ordinary ns characters.

   Deliberately narrower than the reader: `+ ! ? < > = '` are legal in a
   Clojure symbol but essentially unseen in a namespace or alias, and
   admitting them lets reader noise through. The leading-letter rule is what
   matters — it is what rejects `!` (from `(symbol \"!/!\")`) and `.yJ>`."
  [s]
  (boolean (and (string? s) (re-matches ns-prefix-re s))))
(defn extract-ns-refs
  "Extract namespace-reference prefixes from `form-text` via AST traversal.

   Returns a set of unique namespace strings — every `prefix` from a
   namespace-qualified symbol like `prefix/sym`, keeping only those SHAPED
   like a namespace (`ns-prefix-shaped?`). Excludes `clojure.core`, `clj`,
   `cljs`, and blank prefixes. Prefixes may be ALIASES (e.g. \"z\") or fully
   qualified namespaces (e.g. \"clojure.string\"); this function cannot
   distinguish without a source ns declaration. Use `extract-ns-requires`
   for alias→fq resolution.

   The shape filter is not cosmetic. Callers turn these prefixes into
   requires, and the reader will hand back prefixes that cannot name a
   namespace at all — `(symbol \"!/!\")` yields `!`, `.yJ>/x` yields `.yJ>`.
   Emitting a require for one produces a file that does not load.

   AST traversal: walks parsed form tree and inspects only `:token` nodes
   with namespace-qualified symbol values. Strings, keywords (incl.
   namespaced like `:elisp/eval-failed` and `::ns/kw`), regex literals,
   and comments are skipped at the parser level. `:quote` subtrees
   (e.g. `'foo/bar`) are pruned by `ns-tokens` so dynamic resolution
   targets do not leak into the ref set.

   Returns #{} when input is nil, blank, or unparseable."
  [form-text]
  (if (str/blank? form-text)
    #{}
    (rescue #{}
      (->> (ns-tokens form-text)
           (keep (fn [v] (when (and (symbol? v) (namespace v)) (namespace v))))
           (filter ns-prefix-shaped?)
           (remove #{"clojure.core" "clj" "cljs"})
           (into #{})))))
(defn ns-decl->alias-map
  "Build alias→require-map index from parsed ns declaration.
   ns-decl is the output of structural.parse/extract-ns-declaration,
   shape: {:requires [{:ns str :as str|nil :refer [str]|nil}]}.

   Returns {alias-str → {:ns fq :as alias}}. Skips requires with no :as."
  [ns-decl]
  (into {}
        (keep (fn [{:keys [ns as]}]
                (when (and ns as (not (str/blank? as)))
                  [as {:ns ns :as as}])))
        (:requires ns-decl)))
(defn ns-decl->fq-map
  "Build fq-ns→require-map index from parsed ns declaration.
   Returns {fq-ns-str → {:ns fq :as alias}}."
  [ns-decl]
  (into {}
        (keep (fn [{:keys [ns as]}]
                (when ns
                  [ns {:ns ns :as as}])))
        (:requires ns-decl)))
(defn ns-decl->refer-map
  "Build refer-sym→fq-ns index from parsed ns declaration.
   Returns {refer-sym-str → fq-ns-str}. Later wins on conflict."
  [ns-decl]
  (reduce (fn [acc {:keys [ns refer]}]
            (if (seq refer)
              (reduce (fn [m sym] (assoc m sym ns)) acc refer)
              acc))
          {}
          (:requires ns-decl)))
(defn collect-bare-tokens
  "Scan `text` for bare identifier tokens via AST traversal. Returns
   set of strings.

   AST migration: same primitive as
   `collect-used-bare-symbols` — walks parsed forms, collects symbol
   names, and uses the namespace part for namespace-qualified symbols
   so `db/save!` contributes `\"db\"` (matching the regex-era contract
   that captured the alias before `/` but not the callee after).
   Keyword tokens are skipped automatically."
  [text]
  (if (str/blank? text)
    #{}
    (rescue #{}
      (->> (ns-tokens text)
                 (keep (fn [v]
                         (cond
                           (and (symbol? v) (namespace v)) (namespace v)
                           (symbol? v)                     (name v)
                           :else                           nil)))
                 (into #{})))))
(defn extract-ns-requires
  "Extract ns-require maps from form body text, resolving aliases against
   the source ns declaration.

   Params:
     form-text — Clojure form body string
     ns-decl   — parsed source ns declaration (structural.parse/extract-ns-declaration)
                 {:requires [{:ns str :as str|nil :refer [str]|nil}]}

   Returns set of require maps: #{{:ns fq :as alias :refer [syms]}} ...}

   Resolution rules:
   1. For each `prefix/sym` reference in form-text:
      - If prefix matches a source alias → emit {:ns source-fq :as prefix}
      - Else if prefix contains `.` (fully qualified) → emit
          {:ns prefix :as (source-alias-for-fq OR last-segment prefix)}
      - Else → drop (bare alias with no source binding is garbage)
   2. For each bare symbol token matching a source :refer entry → emit
      {:ns source-fq :refer #{sym}}
   3. Merge entries sharing the same :ns (accumulate refers, prefer explicit :as).
   4. Exclude noise namespaces (clojure.core, clj, cljs) and Java class
      references (any prefix whose last segment starts with an uppercase
      letter — e.g. `java.time.Instant`, `clojure.lang.PersistentVector`).
      Java classes belong in `:import`, not `:require`.

   Quoted symbols (`'foo/bar`) are pruned upstream by `ns-tokens`, so
   `requiring-resolve` / `find-var` arguments do not leak into the
   require set."
  [form-text ns-decl]
  (if (str/blank? form-text)
    #{}
    (let [alias->req (ns-decl->alias-map ns-decl)
          fq->req    (ns-decl->fq-map ns-decl)
          refer->fq  (ns-decl->refer-map ns-decl)
          noise-ns   #{"clojure.core" "clj" "cljs"}
          java-class-prefix?
          (fn [^String prefix]
            (when (and prefix (str/includes? prefix "."))
              (let [last-seg (last (str/split prefix #"\."))]
                (and (string? last-seg)
                     (pos? (count last-seg))
                     (Character/isUpperCase (.charAt last-seg 0))))))
          ;; 1. Qualified/aliased refs — AST-derived prefixes
          prefixes   (try
                       (->> (ns-tokens form-text)
                            (keep (fn [v]
                                    (when (and (symbol? v) (namespace v))
                                      (namespace v)))))
                       (catch Exception _ ()))
          qual-entries
          (keep (fn [prefix]
                  (cond
                    (contains? noise-ns prefix) nil
                    (java-class-prefix? prefix) nil
                    ;; alias in source → resolve to fq
                    (contains? alias->req prefix)
                    (alias->req prefix)
                    ;; fully qualified (contains .)
                    (str/includes? prefix ".")
                    (if-let [existing (fq->req prefix)]
                      {:ns prefix :as (or (:as existing) (last (str/split prefix #"\.")))}
                      {:ns prefix :as (last (str/split prefix #"\."))})
                    ;; bare alias not in source → cannot resolve — drop
                    :else nil))
                prefixes)
          ;; 2. Bare :refer'd symbols
          bare-syms  (collect-bare-tokens form-text)
          refer-entries
          (keep (fn [sym]
                  (when-let [fq (refer->fq sym)]
                    (when-not (contains? noise-ns fq)
                      (let [existing (fq->req fq)]
                        {:ns    fq
                         :as    (:as existing)
                         :refer #{sym}}))))
                bare-syms)
          ;; 3. Merge by :ns
          all-entries (concat qual-entries refer-entries)
          merged      (reduce (fn [acc {:keys [ns as refer]}]
                                (update acc ns
                                        (fn [cur]
                                          (let [cur-refer (:refer cur)
                                                new-refer (into (or cur-refer #{})
                                                                (or refer #{}))]
                                            {:ns    ns
                                             :as    (or (:as cur) as)
                                             :refer new-refer}))))
                              {}
                              all-entries)]
      ;; 4. Normalize refers → sorted vec (or nil when empty)
      (into #{}
            (map (fn [[_ {:keys [ns as refer]}]]
                   (cond-> {:ns ns}
                     as            (assoc :as as)
                     (seq refer)   (assoc :refer (vec (sort refer))))))
            merged))))
(defn parse-source-ns-decl
  "Read and parse source file's ns declaration. Returns parse/ns-decl map
   or {:requires []} fallback when unavailable."
  [source-file]
  (or (when source-file
        (try
          (let [src (slurp source-file)]
            (sparse/extract-ns-declaration src))
          (catch Exception e
            (log/warn "parse-source-ns-decl: failed for" source-file
                      "-" (ex-message e))
            nil)))
      {:requires []}))
(defn bare-symbol-refs
  "Collect the set of UNQUALIFIED symbol names referenced inside `form-text`.
   Pure. Skips qualified syms (alias-prefixed external refs are handled by
   `extract-ns-requires`). Best-effort: tools.reader is used so reader
   conditionals / quoted forms parse without throwing on the recipe path.

   False-positive note: bare locals bound by `let`/`fn`/`loop` are
   indistinguishable from same-ns var refs at the symbol level. The
   missing-deps guard accepts this — the user can override an
   over-eager guard via an explicit allow-list (future work). The bug
   this guard pins (find-target-store) is a clear true-positive: a
   same-ns top-level def referenced from another moving form."
  ([form-text] (bare-symbol-refs form-text #{:clj}))
  ([form-text features]
   (let [acc      (transient #{})
         sentinel ::eof]
     (rescue nil
       (let [reader (java.io.PushbackReader. (java.io.StringReader. (str form-text)))
             opts   {:read-cond :allow :features features}]
         (loop []
           (let [v (try (tr/read opts reader)
                        (catch Throwable _ sentinel))]
             (when (not= v sentinel)
               (walk/postwalk
                (fn [x]
                  (when (and (symbol? x) (nil? (namespace x)))
                    (conj! acc (name x)))
                  x)
                v)
               (recur))))))
     (persistent! acc))))

(def RequireMap
  "One require entry: {:ns fq :as alias|nil :refer [names]|nil}."
  [:map
   [:ns {:optional true} [:maybe :string]]
   [:as {:optional true} [:maybe :string]]
   [:refer {:optional true} [:maybe [:sequential :string]]]])

(def NsDecl
  "A parsed ns declaration (hive-shape.parse/extract-ns-declaration)."
  [:map [:requires {:optional true} [:maybe [:sequential RequireMap]]]])

(def Features
  "Reader-conditional feature set."
  [:set {:gen/elements [#{:clj} #{:cljs} #{:clj :cljs}]} :keyword])

(m/=> ns->file-path [:=> [:cat :string :any] :string])

(m/=> derive-alias [:=> [:cat :string] [:maybe :string]])

(m/=> publicize-form [:=> [:cat [:maybe :string]] [:maybe :string]])

(m/=> ns-tokens [:=> [:cat :string] [:sequential :any]])

(m/=> ns-prefix-shaped? [:=> [:cat :any] :boolean])

(m/=> extract-ns-refs [:=> [:cat [:maybe :string]] [:set :string]])

(m/=> ns-decl->alias-map [:=> [:cat [:maybe NsDecl]]
                          [:map-of :string [:map [:ns :string] [:as :string]]]])

(m/=> ns-decl->fq-map [:=> [:cat [:maybe NsDecl]]
                       [:map-of :string [:map [:ns :string] [:as [:maybe :string]]]]])

(m/=> ns-decl->refer-map [:=> [:cat [:maybe NsDecl]] [:map-of :string [:maybe :string]]])

(m/=> collect-bare-tokens [:=> [:cat [:maybe :string]] [:set :string]])

(m/=> extract-ns-requires [:=> [:cat [:maybe :string] [:maybe NsDecl]]
                           [:set [:map [:ns :string]
                                  [:as {:optional true} :string]
                                  [:refer {:optional true} [:vector :string]]]]])

(m/=> parse-source-ns-decl [:=> [:cat :any] [:map [:requires {:optional true} :any]]])

(m/=> bare-symbol-refs [:function
                        [:=> [:cat :any] [:set :string]]
                        [:=> [:cat :any Features] [:set :string]]])

