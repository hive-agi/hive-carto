(ns hive-carto.cartography.formulas.emit.hygiene
  (:require [clojure.string :as str]
            [malli.core :as m]
            [rewrite-clj.zip :as z]
            [hive-shape.validate :as validate]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p]))

(declare top-level-forms source-symbols declared-requires hygiene-lint requires-used-in map-required-entries)

(defn top-level-forms
  "Sexprs of every top-level form in `source`."
  [source]
  (->> (iterate z/right (z/of-string source))
       (take-while some?)
       (map z/sexpr)))

(defn source-symbols
  "Every symbol token in `source`, read from the rewrite-clj node tree.

   Walking nodes rather than sexprs is what lets hygiene-lint see inside
   reader conditionals: z/sexpr turns `#?(:clj a/x)` into an opaque
   `(read-string \"...\")` call, while the node tree keeps each branch's
   tokens as children of the :reader-macro node. Both #? and #?@ branches,
   for every platform, are therefore visited. Discarded forms (#_) are
   not descended, matching what the reader, and the old sexpr walk, saw."
  [source]
  (->> (p/parse-string-all source)
       (tree-seq #(and (n/inner? %) (not= :uneval (n/tag %))) n/children)
       (filter #(= :token (n/tag %)))
       (map n/sexpr)
       (filter symbol?)))

(defn declared-requires
  "{:nses #{str} :aliases #{str} :refers #{str}} declared by the ns form.

   Reads EVERY :require and :use clause, expands prefix lists in either
   vector or list shape, and counts `:as-alias` as a declared alias. All
   three keys are always present; empty sets when `forms` carries no ns form.

   Renames the keys of hive-shape.validate/ns-form-specs and stringifies
   its symbols."
  [forms]
  (let [ns-form (first (filter #(and (seq? %) (= 'ns (first %))) forms))
        {:keys [require alias refer]} (when ns-form
                                        (validate/ns-form-specs (pr-str ns-form)))]
    {:nses    (into #{} (map str) require)
     :aliases (into #{} (map str) alias)
     :refers  (into #{} (map str) refer)}))

(defn platform-ns-forms
  "The ns form of `source`, read once per platform with its reader
   conditionals resolved, so requires declared inside #? / #?@ count as
   declared. z/sexpr leaves a reader conditional as an opaque
   `(read-string ...)` call, which hid every such require from
   declared-requires; once source-symbols linted the bodies that use them,
   those uses read as undeclared. Reads under :clj, :cljs, :cljr, :bb and no
   feature (the :default branch); a platform whose read fails is skipped.
   [] when `source` has no ns form."
  [source]
  (if-let [ns-loc (->> (iterate z/right (z/of-string source))
                       (take-while some?)
                       (filter #(let [s (z/sexpr %)]
                                  (and (seq? s) (= 'ns (first s)))))
                       first)]
    (let [ns-src (z/string ns-loc)]
      (into []
            (keep (fn [features]
                    (try
                      (binding [*read-eval* false]
                        (read-string {:read-cond :allow :features features} ns-src))
                      (catch Exception _ nil))))
            [#{:clj} #{:cljs} #{:cljr} #{:bb} #{}]))
    []))

(defn hygiene-lint
  "Namespace-qualified symbols whose qualifier is not justified by the ns form:
   not a declared alias, not a required ns, not clojure.core, not the file's
   own ns, and not class-like (uppercase-initial simple qualifier, or dotted
   qualifier whose last segment is uppercase-initial). [] when clean.
   Known limitation (closed): the former sexpr walk did not descend reader
   conditionals (#?). Symbols now come from source-symbols, which reads the
   node tree, so every #? and #?@ branch is linted. Requires declared inside
   a reader conditional of the ns form count as declared on every platform
   (see platform-ns-forms), so a platform-only alias is not a violation."
  [source]
  (let [forms (top-level-forms source)
        ns-form (first (filter #(and (seq? %) (= 'ns (first %))) forms))
        own-ns (when (and ns-form (symbol? (second ns-form)))
                 (str (second ns-form)))
        declared (map declared-requires
                      (cons forms (map list (platform-ns-forms source))))
        nses (into #{} (mapcat :nses) declared)
        aliases (into #{} (mapcat :aliases) declared)
        allowed? (fn [qualifier]
                   (or (contains? aliases qualifier)
                       (contains? nses qualifier)
                       (= "clojure.core" qualifier)
                       (= own-ns qualifier)
                       (if (str/includes? qualifier ".")
                         (let [last-seg (peek (str/split qualifier #"\."))]
                           (boolean (and (seq last-seg)
                                         (Character/isUpperCase (char (first last-seg))))))
                         (Character/isUpperCase (char (first qualifier))))))]
    (->> (source-symbols source)
         (keep (fn [sym]
                 (when-let [qualifier (namespace sym)]
                   (when-not (allowed? qualifier)
                     {:sym sym :alias qualifier}))))
         distinct
         vec)))

(defn requires-used-in
  "Subset of `requires` whose alias/ns/refers actually appear in `body` text.
   Keeps an aliased require when `alias/` occurs, a bare/full-ns require when
   `ns/` occurs, and a :refer require when any referred symbol occurs. Prevents
   harvested-body requires from leaking unused into the methods ns."
  [requires body]
  (let [b (str body)]
    (vec
     (filter (fn [{:keys [ns as refer]}]
               (or (and as (str/includes? b (str as "/")))
                   (and (not as) ns (str/includes? b (str ns "/")))
                   (some #(str/includes? b (str %)) refer)))
             requires))))

(defn map-required-entries
  "Required [[k child] ...] entries of a :map malli VECTOR form. Descends
   [:and x & _] via x. nil when `form` is not a :map/:and vector form."
  [form]
  (cond
    (and (vector? form) (= :map (first form)))
    (let [entries (if (map? (second form)) (drop 2 form) (rest form))]
      (into []
            (keep (fn [entry]
                    (cond
                      (and (vector? entry) (= 2 (count entry)))
                      [(first entry) (second entry)]

                      (and (vector? entry) (= 3 (count entry)))
                      (when-not (:optional (second entry))
                        [(first entry) (nth entry 2)]))))
            entries))

    (and (vector? form) (= :and (first form)))
    (map-required-entries (second form))

    :else nil))

(m/=> platform-ns-forms [:=> [:cat :string] [:vector :any]])

(m/=> hygiene-lint [:=> [:cat :string] [:vector :map]])

(m/=> requires-used-in [:=> [:cat [:vector :map] :string] [:vector :map]])

(m/=> map-required-entries
  [:=> [:cat :any] [:maybe [:vector [:tuple :any :any]]]])

(m/=> source-symbols [:=> [:cat :string] [:sequential :symbol]])
