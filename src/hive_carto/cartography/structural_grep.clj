;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.structural-grep
  "AST-aware structural grep over top-level Clojure forms.

   Complements `structural-search` (arbitrary pattern-match) with a
   definition-oriented filter: walk every top-level form in a file or
   directory, keep those matching form-type / name-pattern / arity, and
   return location + signature metadata.

   Filters (all optional — any omitted means match-all):
     :form-type    — keyword or set of keywords. E.g. :defn, #{:defn :defn-}.
                     Named: :defn :defn- :def :defprotocol :defmulti
                            :defmethod :defmacro :defrecord :deftype.
                     OPEN beyond those: any def-prefixed head classifies as
                     itself (:deftest, :defspec, ...), and any head whose 2nd
                     position is a KEYWORD classifies as its bare head name
                     (:reg-sub for `(rf/reg-sub :items ...)`, :def for
                     `(s/def ::parcela ...)`) — the projection carto scan
                     indexes, so grep and search agree.
     :name-pattern — string (literal exact match by default), regex
                     (java.util.regex.Pattern), or symbol. Matched against
                     the bare (unqualified) name; keyword-registered forms
                     also answer to the \"reg-sub:items\" head-qualified
                     spelling.
     :match-mode   — :literal (default), :glob, or :regex for string
                     :name-pattern / :ns-pattern / :dispatch-pattern values.
                     A Java Pattern and the legacy '/regex/' shorthand remain
                     explicit regex forms.
     :arity        — int, set of ints, or :variadic for `& args` fns.
                     Only consulted for form-types that have arglists
                     (:defn, :defn-, :defmacro, :defmethod).

   Pure on the matcher; file IO is isolated per-file via hive-dsl rescue.
   Does NOT read the carto KG — operates directly on source via rewrite-clj."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-shape.parse.forms :as pforms]
            [hive-shape.parse.meta :as pmeta]
            [hive-shape.parse.tokens :as ptokens]
            [hive-shape.fs.source-exts :as sx]
            [hive-system.fs.core :as fs]
            [rewrite-clj.zip :as z]))

;; =============================================================================
;; Form-type registry
;; =============================================================================

(def ^:private form-type-syms
  "Canonical form-type keyword -> defining symbols. ALIAS table only —
   classification is OPEN: any def-prefixed head not listed here classifies
   as the keyword of its own name (see classify-form)."
  {:ns          #{'ns}
   :defn        #{'defn}
   :defn-       #{'defn-}
   :def         #{'def}
   :defprotocol #{'defprotocol}
   :defmulti    #{'defmulti}
   :defmethod   #{'defmethod}
   :defmacro    #{'defmacro}
   :defrecord   #{'defrecord}
   :deftype     #{'deftype}})

(def ^:private arity-bearing-types
  "Form-types whose arglists are meaningful for arity filtering."
  #{:defn :defn- :defmacro :defmethod})

(defn- coerce-form-types
  "Normalize :form-type input into a set of form-type keywords.
   Accepts keyword, string, symbol, seq/set of same, or nil (match-all)."
  [x]
  (cond
    (nil? x)         nil
    (keyword? x)     #{x}
    (string? x)      #{(keyword x)}
    (symbol? x)      #{(keyword (name x))}
    (coll? x)        (reduce (fn [acc v]
                               (if-let [s (coerce-form-types v)]
                                 (into acc s)
                                 acc))
                             #{}
                             x)
    :else            nil))

;; =============================================================================
;; Name matching
;; =============================================================================

(defn- slash-wrapped?
  "True when `s` is a non-empty string of the form '/.../', the
   user-facing literal shorthand for an inline regex."
  [s]
  (and (string? s)
       (>= (count s) 2)
       (str/starts-with? s "/")
       (str/ends-with? s "/")))

(defn- glob->regex
  "Translate a shell-style glob (only `*` and `?` metachars) to an anchored
   regex. `*` -> `.*`, `?` -> `.`, every other char is quoted literally."
  [glob]
  (->> glob
       (map (fn [c]
              (case c
                \* ".*"
                \? "."
                (java.util.regex.Pattern/quote (str c)))))
       (apply str)
       (format "^%s$")
       re-pattern))

(def ^:private match-modes
  #{:literal :glob :regex})

(defn- normalize-match-mode
  "Coerce the public string/keyword mode to a supported keyword. Unknown and
   omitted modes deliberately fall back to :literal, so punctuation-bearing
   Clojure names (for example `byte-array?`) are safe exact searches."
  [mode]
  (let [mode* (cond
                (keyword? mode) mode
                (string? mode)  (keyword (str/replace mode #"^:" ""))
                :else           nil)]
    (if (contains? match-modes mode*) mode* :literal)))

(defn- regex-source
  "Accept the historic '/regex/' spelling in explicit regex mode too, while
   leaving it available as a literal when callers explicitly ask for
   :literal."
  [pattern]
  (if (slash-wrapped? pattern)
    (subs pattern 1 (dec (count pattern)))
    pattern))

(defn- compile-matcher
  "Return a predicate (fn [s] -> bool) for a name/ns pattern. Single source
   for both compile-name-matcher and compile-ns-matcher.

   Pattern shapes (first match wins):
   - nil               -> match-all
   - java Pattern      -> unanchored regex (re-find)
   - '/regex/' string  -> unanchored regex (re-find), legacy explicit syntax
   - :match-mode :glob -> anchored glob -> regex (re-matches); `*foo*` is a
                          substring match, never a silent 0
   - :match-mode :regex -> unanchored regex (re-find)
   - plain string      -> literal exact equality (the default)
   - symbol            -> exact equality on (name symbol)"
  [pattern match-mode]
  (let [mode          (normalize-match-mode match-mode)
        legacy-regex? (and (nil? match-mode) (slash-wrapped? pattern))]
    (cond
      (nil? pattern)                              (constantly true)
      (instance? java.util.regex.Pattern pattern) (fn [s] (boolean (re-find pattern s)))
      (symbol? pattern)                           (let [t (name pattern)] (fn [s] (= s t)))
      legacy-regex?                               (let [re (re-pattern (regex-source pattern))]
                                                    (fn [s] (boolean (re-find re s))))
      (= :regex mode)                             (let [re (re-pattern (regex-source pattern))]
                                                    (fn [s] (boolean (re-find re s))))
      (= :glob mode)                              (let [re (glob->regex pattern)]
                                                    (fn [s] (boolean (re-matches re s))))
      (string? pattern)                           (fn [s] (= s pattern))
      :else                                       (constantly false))))

(defn- compile-name-matcher
  "Predicate for a bare (unqualified) form-name pattern. See compile-matcher
   for the supported pattern shapes (exact / glob / regex)."
  [pattern match-mode]
  (compile-matcher pattern match-mode))

(defn- compile-ns-matcher
  "Predicate for a namespace-name pattern. See compile-matcher for the
   supported pattern shapes (exact / glob / regex)."
  [pattern match-mode]
  (compile-matcher pattern match-mode))

;; =============================================================================
;; Arity extraction
;; =============================================================================

(defn- variadic-arglist?
  "True if an arglist vector contains `&`."
  [arglist]
  (boolean (some #(= '& %) arglist)))

(defn- arglist-arity
  "Fixed-arity count (args before `&`), or ::variadic if variadic."
  [arglist]
  (if (variadic-arglist? arglist)
    ::variadic
    (count arglist)))

(defn- extract-arities
  "Given a top-level defn/defmacro/defmethod sexpr, return a set of
   arities (ints or ::variadic). Returns nil if arglists cannot be
   determined (e.g. malformed form)."
  [form-sym sexpr]
  (r/rescue
   nil
   (let [;; Skip defining sym + name. For defmethod: also skip dispatch-val.
         tail (cond
                (= 'defmethod form-sym) (drop 3 sexpr)
                :else                   (drop 2 sexpr))
         ;; Drop optional docstring, attr-map, prepost-map etc. Walk forward
         ;; until we find either a vector (single-arity) or a list whose
         ;; first element is a vector (multi-arity body).
         tail (drop-while (fn [x] (and (not (vector? x))
                                       (not (and (seq? x)
                                                 (vector? (first x))))))
                          tail)
         head (first tail)]
     (cond
       (vector? head)  #{(arglist-arity head)}
       (seq? head)     (into #{}
                             (keep (fn [body]
                                     (when (and (seq? body) (vector? (first body)))
                                       (arglist-arity (first body)))))
                             tail)
       :else           nil))))

(defn- arity-matches?
  "Does this form's arity-set satisfy the filter?
   - nil filter => match-all
   - int filter => set contains int
   - set filter => any intersection
   - :variadic   => set contains ::variadic"
  [filter-arity arities]
  (cond
    (nil? filter-arity)       true
    (nil? arities)            false
    (integer? filter-arity)   (contains? arities filter-arity)
    (= :variadic filter-arity) (contains? arities ::variadic)
    (set? filter-arity)       (boolean (some #(or (contains? arities %)
                                                  (and (= :variadic %)
                                                       (contains? arities ::variadic)))
                                             filter-arity))
    :else                     false))

;; =============================================================================
;; Top-level form walker
;; =============================================================================

(defn- top-level-form-zlocs
  "Seq of zlocs at the top of a file (z/of-string + right* iteration).
   Skips whitespace/comments. Only keeps list-tagged nodes."
  [root]
  (->> (iterate z/right* root)
       (take-while some?)
       (filter #(and (not (z/end? %))
                     (= :list (z/tag %))))))

(defn- sexpr-safe
  "Read a zloc as an sexpr; returns ::unreadable on any failure."
  [zloc]
  (r/rescue ::unreadable (z/sexpr zloc)))

(defn- defining-sym
  "First child symbol of a list zloc, or nil."
  [zloc]
  (when-let [down (z/down zloc)]
    (let [s (sexpr-safe down)]
      (when (symbol? s) s))))

(defn- form-name
  "Second child as a bare symbol name (string), or nil.
   For defmethod we still report the bare fn name — dispatch-val is not
   part of the name (see `dispatch-string` for the separate discriminator)."
  [zloc]
  (when-let [down (z/down zloc)]
    (when-let [nxt (z/right down)]
      (let [s (sexpr-safe nxt)]
        (cond
          (symbol? s) (name s)
          :else       nil)))))

(defn- dispatch-string
  "For a `:defmethod` zloc, the dispatch value rendered as source text
   (e.g. \":premium\", \"[:a :b]\"); nil for any other form-type. The dispatch
   literal sits after the multifn name. Surfaced on hits so callers can
   construct the addressable `ns/name::dispatch` handle (CARTO-DISPATCH-QN)."
  [zloc form-type]
  (when (= :defmethod form-type)
    (when-let [down (z/down zloc)]
      (when-let [nm (z/right down)]
        (when-let [disp (z/right nm)]
          (let [s (str/trim (z/string disp))]
            (when-not (str/blank? s) s)))))))

(defn- dispatch-matches?
  "True when no dispatch filter is set, or the form's dispatch literal matches
   the requested discriminator (leading colons normalised on both sides)."
  [dispatch-pred dispatch]
  (or (nil? dispatch-pred)
      (and dispatch
           (dispatch-pred (str/replace dispatch #"^:+" "")))))

(defn- classify-form
  "Return the canonical form-type keyword for a defining-sym, or nil.
   Known heads map via form-type-syms; any other def-prefixed head
   (deftest, defonce, defspec, deftrifecta, ...) classifies as the keyword
   of its own name, so def-like macros the walker has never seen are
   filterable and name-searchable instead of silently invisible.

   `kw-named?` marks a head whose 2nd position is a KEYWORD — the
   registration call forms `(rf/reg-sub :items ...)`, `(s/def ::parcela ...)`,
   `(defevent ::baz ...)`. Those classify as the keyword of the head's BARE
   name (:reg-sub, :def, :defevent).

   The keyword path is gated on the head being UNKNOWN to the shared
   classifier (`ptokens/classify-form-type` -> :other), exactly as the carto
   indexer gates it. Without that gate `(comment :foo)` would grep as
   :comment/\"foo\" while the index holds :comment/nil — the two maps must
   agree on every head, not just the interesting ones."
  [sym kw-named?]
  (or (some (fn [[kw syms]] (when (contains? syms sym) kw))
            form-type-syms)
      (let [n (name sym)]
        (when (or (str/starts-with? n "def")
                  (and kw-named?
                       (= :other (ptokens/classify-form-type sym))))
          (keyword n)))))

(defn- keyword-form-name
  "Bare name of a keyword-registered call form's 2nd position — \"items\" for
   `(rf/reg-sub :items ...)`, \"open-modal\" for `(rf/reg-event-db ::open-modal ...)`.
   nil when the 2nd position is not a keyword token.

   Delegates to the same extractor the carto indexer names these forms with
   (hive-shape.parse.meta), so there is one vocabulary, not two."
  [zloc]
  (when-let [down (z/down zloc)]
    (pmeta/extract-keyword-form-name down)))

(def ^:dynamic *classifier*
  "DIP seam: `(fn [head-sym kw-named?] -> form-type-keyword | nil)` — the single
   decision of WHAT counts as a named top-level form. Bound to `classify-form`.

   Public and rebindable so a caller can drive the REAL walk with a different
   vocabulary — a dialect experiment, or a mutation suite proving the walk
   depends on this decision — without reimplementing the walker to do it."
  #'classify-form)

;; =============================================================================
;; Matcher
;; =============================================================================

(defn- match-top-form
  "Check a top-level list zloc against the compiled filters.
   Returns a hit map on match, nil otherwise.

   Classification goes through `*classifier*` (the rebindable seam), not
   `classify-form` directly. Keyword-registered forms are named by their
   keyword and additionally answer to the head-qualified spelling
   (\"reg-sub:items\"), the same handle carto search projects into a qn."
  [{:keys [name-pred arity-filter form-type-set dispatch-pred]} zloc]
  (when-let [defsym (defining-sym zloc)]
    (let [kw-name (keyword-form-name zloc)]
      (when-let [form-type (*classifier* defsym (some? kw-name))]
        (when (or (nil? form-type-set) (contains? form-type-set form-type))
          (when-let [fname (or (form-name zloc) kw-name)]
            (when (or (name-pred fname)
                      (and kw-name
                           (name-pred (str (name form-type) ":" fname))))
              (let [dispatch (dispatch-string zloc form-type)]
                (when (dispatch-matches? dispatch-pred dispatch)
                  (let [arities (when (contains? arity-bearing-types form-type)
                                  (let [sx (sexpr-safe zloc)]
                                    (when (not= ::unreadable sx)
                                      (extract-arities defsym sx))))]
                    (when (arity-matches? arity-filter arities)
                      (let [[line col] (z/position zloc)]
                        (cond-> {:line      line
                                 :col       col
                                 :form-type form-type
                                 :name      fname
                                 :match-str (z/string zloc)}
                          dispatch (assoc :dispatch dispatch)
                          arities  (assoc :arities
                                          (mapv #(if (= ::variadic %) :variadic %)
                                                arities)))))))))))))))

;; =============================================================================
;; File IO
;; =============================================================================

(defn- slurp-safe
  [path]
  (r/rescue nil (slurp path)))

(def ^:private clj-exts
  "Extensions a structural grep walks: every extension carto tracks.

   Derived, for the reason `structural-search/clj-exts` is: the enumeration
   this replaced stopped at #{clj cljs cljc edn}, so grep silently disagreed
   with the index about which files exist."
  sx/tracked-source-exts-bare)

(defn- expand-path
  [path]
  (fs/expand-path path clj-exts))

(defn expand-paths
  "Expand path entries (files or directories) to the distinct Clojure source
   files they cover. Nonexistent entries expand to nothing — callers needing
   loud failure validate existence first (see handlers.structural)."
  [paths]
  (->> paths (mapcat expand-path) distinct vec))

(defn- build-filters
  "Compile raw filter inputs into a fast matcher-spec."
  [{:keys [form-type name-pattern arity dispatch-pattern ns-pattern match-mode]}]
  (let [form-type-set (coerce-form-types form-type)
        name-pred     (compile-name-matcher name-pattern match-mode)
        ns-pred       (compile-ns-matcher ns-pattern match-mode)
        dispatch-pred (when dispatch-pattern
                        (compile-name-matcher
                         (if (string? dispatch-pattern)
                           (str/replace dispatch-pattern #"^:+" "")
                           dispatch-pattern)
                         match-mode))
        arity-filter  (cond
                        (nil? arity)                         nil
                        (keyword? arity)                     arity
                        (integer? arity)                     arity
                        (and (coll? arity) (not (map? arity)))
                        (into #{} (map #(cond
                                          (integer? %) %
                                          (keyword? %) %
                                          (string? %)  (r/rescue nil (Integer/parseInt %))
                                          :else nil)
                                       arity))
                        :else                                nil)]
    {:form-type-set form-type-set
     :name-pred     name-pred
     :ns-pred       ns-pred
     :dispatch-pred dispatch-pred
     :arity-filter  arity-filter}))

(defn- protocol-method-hits
  "defprotocol method signatures are NESTED, so the top-level walker misses
   them. Surface them as `:defprotocol-method` hits (with :parent protocol) when
   the form-type filter admits members. Reuses the single-source-of-truth
   enumerator in parse.forms."
  [source {:keys [name-pred]}]
  (->> (pforms/protocol-method-forms source)
       (filter #(name-pred (:name %)))
       (mapv (fn [m]
               {:line      (:line m)
                :col       (:col m)
                :form-type :defprotocol-method
                :name      (:name m)
                :parent    (:parent m)
                :match-str (:body-str m)}))))

(defn search-source
  "Walk every TOP-LEVEL form in `source`, return matching hits (no :file).
   When :ns-pattern is set and the source's own namespace does not match, the
   whole file is skipped (returns []). defprotocol methods (nested) are surfaced
   as :defprotocol-method hits when the :form-type filter is unset or admits
   them. String patterns are literal by default; opt into :glob or :regex with
   :match-mode. Pure - no IO."
  [source filters]
  (r/rescue
   []
   (let [compiled      (build-filters filters)
         ft            (:form-type filters)
         ;; Normalise via the same coercion build-filters uses so a STRING or
         ;; symbol form-type ("ns", "defprotocol-method") gates protocol-member
         ;; inclusion identically to a keyword (else a string leaked members in).
         ft-set        (coerce-form-types ft)
         members-only? (= ft-set #{:defprotocol-method})
         want-members? (or (nil? ft-set) (contains? ft-set :defprotocol-method))
         root          (z/of-string source {:track-position? true})]
     (if-not ((:ns-pred compiled) (str (pforms/source-ns source)))
       []
       (let [top-hits    (if members-only?
                           []
                           (->> (top-level-form-zlocs root)
                                (keep #(match-top-form compiled %))
                                vec))
             member-hits (when want-members?
                           (protocol-method-hits source compiled))]
         (into top-hits (or member-hits [])))))))

(defn search-file
  "Scan a single file for top-level forms matching filters.

   Input:  {:file str  + filter keys (:form-type :name-pattern :ns-pattern :arity)}
   Output: [{:file :line :col :form-type :name :arities :match-str}]

   Silent on read failures - returns [] rather than crashing."
  [{:keys [file] :as params}]
  (if-let [source (slurp-safe file)]
    (let [filters (select-keys params [:form-type :name-pattern :arity :dispatch-pattern :ns-pattern :match-mode])]
      (->> (search-source source filters)
           (mapv #(assoc % :file file))))
    []))

(defn search-files
  "Aggregate search-file across paths (files or directories).

   Input:  {:paths [str] + filter keys}
   Output: [{:file :line :col :form-type :name :arities :match-str}]

   Per-file failure isolation via rescue."
  [{:keys [paths] :as params}]
  (let [filters (select-keys params [:form-type :name-pattern :arity :dispatch-pattern :ns-pattern :match-mode])]
    (->> (expand-paths paths)
         (mapcat (fn [file]
                   (r/rescue []
                             (search-file (assoc filters :file file)))))
         vec)))

;; =============================================================================
;; Rich comment — examples
;; =============================================================================

(comment
  ;; Every defn named handle-* in tools.clj
  (search-files
   {:paths        ["src/hive_knowledge/cartography"]
    :form-type    :defn
    :name-pattern "handle-*"
    :match-mode   :glob})

  ;; All defprotocols
  (search-files
   {:paths ["src"] :form-type :defprotocol})

  ;; 2-arity defns
  (search-files
   {:paths ["src"] :form-type #{:defn :defn-} :arity 2})

  ;; Variadic only
  (search-files
   {:paths ["src"] :form-type :defn :arity :variadic})
  )