(ns hive-carto.cartography.scan.alias-edge
  "Source-derived edges for `(def alias other.ns/var)` re-exports.

   clj-kondo reports the initializer as an ordinary var usage, which loses the
   distinction between a re-export and a call.  This collector reads only
   top-level forms, resolves namespace aliases/refers from the ns declaration,
   and emits a dedicated :def-alias edge when both endpoint defs are indexed."
  (:require [hive-shape.fs.source-exts :as sx]
            [hive-carto.cartography.source-forms :as source-forms]
            [hive-carto.cartography.ns-context :as ns-context]))

(defn- def-alias-init
  [form]
  (when (and (seq? form) (= 'def (first form)))
    (let [[_ alias-name & body] form
          body (if (string? (first body)) (next body) body)]
      (when (and (symbol? alias-name)
                 (nil? (namespace alias-name))
                 (= 1 (count body))
                 (symbol? (first body)))
        [alias-name (first body)]))))

(defn- target-qn
  [{:keys [ns-name aliases refers]} target]
  (let [prefix    (namespace target)
        target-ns (if prefix
                    (get aliases prefix prefix)
                    (get refers (name target)))]
    (when (and target-ns (not= ns-name target-ns))
      (str target-ns "/" (name target)))))

(def ^:private def-token
  "A list whose head is the symbol `def`: `(`, optional whitespace, `def`, and
   then anything that cannot continue a symbol. Every form `def-alias-init`
   accepts matches it, so a source without a match has no candidate."
  #"\(\s*def(?![\p{L}\p{N}*+!\-_'?<>=/.:#$%&|])")

(defn source->def-aliases
  "Return source-level alias facts as
   [{:from-qn :to-qn :line :col} ...]. Only a top-level `def` whose sole
   initializer is a symbol resolving to another namespace qualifies.

   The alias/refer context comes from `cartography.ns-context`, the one builder,
   so a prefix-list alias resolves here as it does everywhere else. `fallback-ns`
   names the namespace when the source declares none.

   Two cheap gates keep the full-scan cost down without changing the answer.
   A source with no `(def` token cannot hold a candidate, so it is not read.
   The ns context, which outlines the whole file, is built only when at least
   one candidate `def` was read. Before this, a full scan spent about 15% of
   its allocation on contexts nothing used."
  ([source fallback-ns]
   (source->def-aliases source fallback-ns #{:clj}))
  ([source fallback-ns features]
   (let [cands (if (and (string? source) (re-find def-token source))
                 (into []
                       (keep (fn [form]
                               (when-let [init (def-alias-init form)]
                                 [form init])))
                       (source-forms/read-forms source features))
                 [])]
     (if (empty? cands)
       []
       (let [ctx     (ns-context/ns-context source)
             context (cond-> ctx
                       (nil? (:ns-name ctx)) (assoc :ns-name (str fallback-ns)))]
         (into []
               (keep (fn [[form [alias-name target]]]
                       (when-let [to-qn (target-qn context target)]
                         (let [{:keys [line column]} (meta form)]
                           (cond-> {:from-qn (str (:ns-name context) "/" (name alias-name))
                                    :to-qn   to-qn}
                             (integer? line)   (assoc :line line)
                             (integer? column) (assoc :col column))))))
               cands))))))

(defn- reader-feature-passes
  "Feature-sets to read `file` under, one pass each, or `[]` when no registered
   dialect consumes its extension.

   The registry's answer. The cond this replaced returned `[]` for every
   extension outside .clj/.cljs/.cljc, so a def-alias in a .cljd, .cljel, .bb
   or .cljr file contributed no edge at all."
  [file]
  (if (sx/dialect-of-path file)
    (sx/reader-passes-for-path file)
    []))

(defn collect-def-alias-edges
  "Read `file-ns` ({path -> ns}) and resolve source alias facts against
   `name->id`. Unreadable files and unresolved endpoints contribute no edge."
  [file-ns name->id]
  (into []
        (comp
         (mapcat (fn [[file fallback-ns]]
                   (try
                     (let [source (slurp file)]
                       (mapcat (fn [features]
                                 (map #(assoc % :file file)
                                      (source->def-aliases source fallback-ns features)))
                               (reader-feature-passes file)))
                     (catch Throwable _
                       []))))
         (keep (fn [{:keys [from-qn to-qn file line col]}]
                 (when-let [from-id (get name->id from-qn)]
                   (when-let [to-id (get name->id to-qn)]
                     (cond-> {:from        from-id
                              :to          to-id
                              :relation    :def-alias
                              :source-type :automated
                              :confidence  1.0
                              :file        file}
                       (integer? line) (assoc :line line)
                       (integer? col)  (assoc :col col))))))
         (distinct))
        file-ns))
