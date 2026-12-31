(ns hive-carto.cartography.handlers.structural
  "Handlers for structural-search, structural-grep, try-finally-scan,
   ensure-require, ns-edit."
  (:require [clojure.string :as str]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result preview-flag]]
            [hive-carto.cartography.search-paths :as sp]
            [hive-carto.cartography.structural-search :as sgrep]
            [hive-carto.cartography.structural-grep :as struct-grep]
            [hive-carto.carto-editing.ns-form :as ns-form]
            [hive-shape.fs.ops :as file-ops]
            [hive-shape.rewrite.try-finally :as try-finally]
            [hive-dsl.result :as r :refer [rescue]]
            [clojure.data.json :as json]
            [clojure.walk :as walk]
            [hive-carto.cartography.handlers.scope-hint :as scope-hint]
            [hive-carto.cartography.pattern-source :as ps]
            [hive-carto.cartography.ns-edit-guard :as ns-edit-guard]
            [hive-carto.carto-editing.write-seam :as write-seam]
            [hive-carto.cartography.handlers.foreign-ops :as foreign-ops]
            [hive-carto.cartography.lang.file-route :as route]
            [hive-shape.validate :as hive-validate]
            [malli.core :as m]))

(declare coerce-pattern coerce-arity coerce-name-pattern coerce-match-mode coerce-op
         coerce-limit dispatch-write-event! handle-structural-grep)

(defn- missing-search-paths
  [paths error]
  (when-not error
    (into [] (remove #(.exists (java.io.File. (str %)))) paths)))

(defn- missing-paths-message
  [missing]
  (str "structural-grep: path(s) not found on disk: " (pr-str missing)
       " - check for typos; a nonexistent path would otherwise "
       "silently match nothing."))

(defn- missing-paths-error
  [missing]
  (error-result (missing-paths-message missing)))

(defn structural-search-answer
  "The structural-search answer for `params` as data: `{:error msg}`, or the
   match map {:command :pattern :paths :count :matches} merged with the
   scope report. Paths resolve once; an explicit path missing on disk is an
   error. `:pattern` is source text or a form."
  [{:keys [pattern scope directory scope-source] :as params}]
  (if (nil? pattern)
    {:error "Provide :pattern — a Clojure form or source text describing the shape to match"}
    (let [{:keys [paths error]} (sp/resolve-search-paths params)
          missing (missing-search-paths paths error)
          parsed  (when-not (or error (seq missing))
                    (try {:ok (coerce-pattern pattern)}
                         (catch Exception e {:error (ex-message e)})))]
      (cond
        error           {:error error}
        (seq missing)   {:error (missing-paths-message missing)}
        (:error parsed) {:error (str "Failed to parse 'pattern' as Clojure source: "
                                     (:error parsed))}
        :else
        (let [pat  (:ok parsed)
              hits (sgrep/search-files {:paths paths :pattern pat})]
          (merge {:command "structural-search"
                  :pattern (if (string? pattern) pattern (pr-str pat))
                  :paths   paths
                  :count   (count hits)
                  :matches hits}
                 (scope-hint/scope-report
                  {:hit-count    (count hits)
                   :scope        (or directory scope)
                   :scope-source scope-source})))))))

(defn handle-structural-search
  "AST-aware code search via rewrite-clj pattern match.

   Patterns are Clojure data structures:
   - ?sym captures matched subform by symbol name
   - _ matches anything without capture
   - lists/vectors match element-wise (fixed length)
   - reader syntax in a source pattern matches only that syntax: `#(…)` a fn
     literal, `'x` a quote, `@x` a deref (`pattern-source/reader-forms`)
   - everything else: exact equality

   Params: {:pattern str|form (required, Clojure source text or a form)
            :paths  [str]|str    — files or directories (default: cwd)
            :file   str          — single-file shortcut}

   A pattern that does not parse, or uses syntax a pattern refuses (`#?`,
   `#=`, `::kw`, several forms), is an error result naming the reason, as is
   an explicit path missing on disk.

   Carries :scope-source; a zero-match result whose paths came from a
   cwd-guessed scope says so in :hint. The answer is
   `structural-search-answer` as one text result.

   Example: pattern='(try ?body (catch Exception _ nil))' finds all silent swallows."
  [params]
  (let [a (structural-search-answer params)]
    (if (:error a)
      (error-result (:error a))
      (text-result a))))

(defn ast-value?
  "True when `v` carries a request: non-nil and not a blank string."
  [v]
  (and (some? v) (not (and (string? v) (str/blank? v)))))

(defn ast-param
  "The first of `:pattern` / `:query` in `params` that `ast-value?` accepts,
   as `[key value]`, or nil. structural-grep reads neither;
   `route-ast-param` decides what the caller meant by it."
  [params]
  (some (fn [k] (let [v (get params k)] (when (ast-value? v) [k v])))
        [:pattern :query]))

(defn sexp-text?
  "True when `v` is a form, or source text that opens as one (`(`, `[`, `{`)."
  [v]
  (if (string? v)
    (contains? #{\( \[ \{} (first (str/triml v)))
    (coll? v)))

(defn segment-wildcards
  "Parsed pattern data with the ast-grep / prose wildcard SYMBOLS rewritten:
   `$$$`, `$&`, `...` and `?_*` become numbered `?&restN` segment variables,
   numbered past every `?&restN` symbol the pattern already holds, and an
   ast-grep metavariable `$NAME` (a letter, then letters, digits, `_` or `-`)
   becomes the capture `?name`. Strings and other literals are left alone.
   Any other `$`-prefixed symbol throws ex-info naming it."
  [pattern]
  (let [taken (into #{}
                    (comp (filter symbol?) (map str) (filter #(str/starts-with? % "?&rest")))
                    (tree-seq coll? seq pattern))
        n     (atom 0)
        fresh (fn [] (some #(when-not (taken %) (symbol %))
                           (repeatedly #(str "?&rest" (swap! n inc)))))]
    (walk/postwalk
     (fn [x]
       (if-not (symbol? x)
         x
         (let [s (str x)]
           (cond
             (#{"$$$" "$&" "..." "?_*"} s)
             (fresh)

             (re-matches #"\$[A-Za-z][A-Za-z0-9_-]*" s)
             (symbol (str "?" (str/lower-case (subs s 1))))

             (str/starts-with? s "$")
             (throw (ex-info (str "Unknown pattern variable " s ": write a capture as "
                                  "?name, or the rest of a form as ?&rest")
                             {:symbol s}))

             :else x))))
     pattern)))

(defn regex-source?
  "True when `text` is written in explicit regex syntax: it holds `|`, `^`,
   `$` or a backslash, and compiles as a java regex. Identifier characters
   alone (`?`, `+`, `*`, `.`, `!`) never make text a regex."
  [text]
  (let [t (str text)]
    (boolean (and (re-find #"[|^$\\]" t)
                  (r/ok? (r/try-effect (re-pattern t)))))))

(defn name-route
  "How structural-grep reads plain `text` sent as :pattern / :query: as a
   form-name filter `{:name-pattern s :match-mode \"regex\"}`, or nil for
   prose (inner whitespace; no form name holds a space).

   A namespace prefix (`my.ns/f`) and a keyword's colon and namespace
   (`:ns/k`) are stripped to the bare name. Text in explicit regex syntax
   (`regex-source?`) is used as written; any other text is matched as a
   literal substring, quoted so `?`, `+`, `*` and `.` mean themselves."
  [text]
  (let [t (str/trim (str text))
        t (cond-> t
            (and (str/starts-with? t ":") (> (count t) 1)) (subs 1))
        i (str/last-index-of t "/")
        t (if (and i (pos? i) (< (inc i) (count t)) (not (regex-source? t)))
            (subs t (inc i))
            t)]
    (when-not (or (str/blank? t) (re-find #"\s" t))
      (if (regex-source? t)
        {:name-pattern t :match-mode "regex"}
        {:name-pattern (java.util.regex.Pattern/quote t) :match-mode "regex"}))))

(defn form-filters
  "The structural-grep form filters `ast-value?` accepts in `params`, in a
   fixed order: :name-pattern :form-type :arity :ns-pattern."
  [params]
  (filterv #(ast-value? (get params %)) [:name-pattern :form-type :arity :ns-pattern]))

(defn with-routed
  "A successful text `result` with `routed` stated as its :routed key; an
   error result is returned unchanged."
  [result routed]
  (let [m (rescue nil (json/read-str (:text result) :key-fn keyword))]
    (if (or (nil? m) (:error m))
      result
      (text-result (assoc m :routed routed)))))

(defn limit-matches
  "A structural-search answer map with its :matches capped at `lim`: :count
   is the kept count, :total the uncapped one, :truncated? whether any were
   dropped. An answer carrying :error is returned unchanged."
  [answer lim]
  (if (:error answer)
    answer
    (let [hits  (vec (:matches answer))
          total (count hits)
          kept  (vec (take lim hits))]
      (assoc answer :matches kept :count (count kept) :limit lim
             :total total :truncated? (> total lim)))))

(defn classify-ast-param
  "Pure: how structural-grep answers `ast-key` (:pattern or :query) holding
   `v`, given the rest of `params`. One of
     {:route :structural-search :pattern form}       ; s-expression, no form filters
     {:route :name-pattern :name-pattern s :match-mode m} ; identifier text
     {:route :refuse :message str}                   ; anything else
   Never runs a search."
  [ast-key v params]
  (let [quoted (pr-str (str v))]
    (cond
      (and (sexp-text? v) (seq (form-filters params)))
      {:route   :refuse
       :message (str "structural-grep: an s-expression " ast-key " runs as structural-search, "
                     "which matches the shape only; it cannot also apply "
                     (str/join ", " (map #(str ":" (name %)) (form-filters params)))
                     ". Send the shape alone (`carto structural-search pattern=" quoted
                     "`) or the filters alone (no " ast-key "). Nothing was searched.")}

      (sexp-text? v)
      (let [parsed (r/try-effect (segment-wildcards (coerce-pattern v)))]
        (if (r/err? parsed)
          {:route   :refuse
           :message (str "structural-grep: the s-expression " ast-key " " quoted
                         " is not a usable pattern: " (:message parsed)
                         ". Nothing was searched.")}
          {:route :structural-search :pattern (:ok parsed)}))

      (and (not (ast-value? (:name-pattern params))) (name-route v))
      (assoc (name-route v) :route :name-pattern)

      :else
      {:route   :refuse
       :message (str "structural-grep filters top-level forms by :name-pattern / :form-type / "
                     ":arity / :ns-pattern and has no " ast-key " param. Pick the call you meant: "
                     "a form NAME -> `carto structural-grep name-pattern=\"" (str/trim (str v))
                     "\" match-mode=\"regex\"`; text or a concept anywhere in code -> `carto "
                     "multi-search query=" quoted "`; an s-expression shape -> `carto "
                     "structural-search pattern=\"(defn ?name ?&body)\"`. Nothing was searched.")})))

(defn route-ast-param
  "Answer a structural-grep call that carried `ast-key` (:pattern or :query)
   with value `v`, by the route `classify-ast-param` picks: run
   structural-search on the pattern (capped by :limit), run the grep with the
   name filter, or refuse. A routed answer carries
   `:routed {:from k :to command ...}` naming how the param was read."
  [ast-key v params]
  (let [base (dissoc params :pattern :query :routed)
        k    (name ast-key)
        {:keys [route] :as c} (classify-ast-param ast-key v params)]
    (case route
      :structural-search
      (let [a (-> (structural-search-answer (assoc base :pattern (:pattern c)))
                  (limit-matches (coerce-limit (:limit params))))]
        (if (:error a)
          (error-result (str (:error a) " (the s-expression " ast-key
                             " was routed to structural-search)"))
          (text-result (assoc a :routed {:from k :to "structural-search"
                                         :pattern (pr-str (:pattern c))}))))

      :name-pattern
      (with-routed
       (handle-structural-grep
        (assoc base :name-pattern (:name-pattern c) :match-mode (:match-mode c)))
       {:from k :to "name-pattern"
        :name-pattern (:name-pattern c) :match-mode (:match-mode c)
        :note (str "matched against top-level form NAMES; for text or a "
                   "keyword inside bodies use `carto refs` or `carto "
                   "multi-search query=...`")})

      (error-result (:message c)))))

(defn- coerce-namespace-pattern
  [pattern]
  (cond (nil? pattern)    nil
        (string? pattern) (when-not (str/blank? pattern) pattern)
        (symbol? pattern) pattern
        :else             nil))

(defn- indexed-namespace-file
  "File for an index row only when its qn belongs to exactly `namespace`."
  [namespace {:keys [qn file]}]
  (when (and qn file)
    (let [i (str/last-index-of qn "/")
          row-ns (if i (subs qn 0 i) qn)]
      (when (= row-ns namespace) file))))

(defn- namespace->files
  "Resolve a literal namespace through the existing optional carto index port."
  [namespace scope]
  (if-let [search (rescue nil
                    (requiring-resolve 'hive-carto.carto-editing.queries/carto-search))]
    (->> (rescue [] (search {:ns-pattern namespace :scope scope
                             :locations? true :limit 10000}))
         (keep #(indexed-namespace-file namespace %))
         distinct vec)
    []))

(defn- explicit-search-paths?
  [{:keys [file paths]}]
  (or (and (string? file) (seq file))
      (and paths (or (string? paths) (seq paths)))))

(defn- exact-namespace
  [namespace match-mode]
  (when (and (string? namespace)
             (not= :glob match-mode)
             (not= :regex match-mode)
             (not (and (str/starts-with? namespace "/")
                       (str/ends-with? namespace "/"))))
    namespace))

(defn- grep-filter-context
  "Pure request normalization; source values are read only from `params`."
  [{:keys [form-type name-pattern arity ns-pattern match-mode scope scope-source
           directory file paths limit]
    :as params}]
  (let [namespace (coerce-namespace-pattern ns-pattern)
        match-mode* (coerce-match-mode match-mode)]
    {:params params
     :filters {:form-type form-type
               :name-pattern (coerce-name-pattern name-pattern)
               :ns-pattern namespace
               :match-mode match-mode*
               :arity (coerce-arity arity)}
     :exact-ns (exact-namespace namespace match-mode*)
     :explicit? (explicit-search-paths? params)
     :have-scope? (pos? (count (str (or directory scope))))
     :scope (or directory scope)
     :scope-source scope-source
     :limit (coerce-limit limit)}))

(defn- resolve-query-paths
  "Boundary for the optional namespace-index lookup."
  [{:keys [exact-ns explicit? scope] :as query}]
  (assoc query :resolved
         (when (and exact-ns (not explicit?))
           (namespace->files exact-ns scope))))

(defn- collect-grep-query
  "Collect the original request and its normalized namespace-index paths."
  [params]
  (resolve-query-paths (grep-filter-context params)))

(defn- missing-index-error
  [exact-ns]
  (error-result
   (str "structural-grep: namespace " (pr-str exact-ns)
        " is not in the carto index and no :scope/:paths/:file was given. "
        "Run `carto scan :scope <dir>` first, or pass :file/:paths/:scope.")))

(defn- grep-query-error
  [{:keys [exact-ns explicit? resolved have-scope?]}]
  (when (and exact-ns (not explicit?) (empty? resolved) (not have-scope?))
    (missing-index-error exact-ns)))

(defn- empty-search-error
  [paths]
  (error-result
   (str "structural-grep: no Clojure source files under " (pr-str paths)
        " - nothing was searched.")))

(defn- collect-search-plan
  "Promote a query to its path resolution and expanded file collection."
  [{:keys [params resolved] :as query}]
  (let [params* (if (seq resolved) (assoc params :paths resolved) params)
        {:keys [paths error]} (sp/resolve-search-paths params*)
        missing (missing-search-paths paths error)
        files (when-not (or error (seq missing))
                (struct-grep/expand-paths paths))]
    (assoc query :paths paths :path-error error
           :missing missing :files files)))

(defmulti ^:private search-outcome
  "Classify the boundary before running a source search."
  (fn [{:keys [path-error missing files]}]
    (cond path-error :path-error
          (seq missing) :missing-paths
          (empty? files) :empty-search
          :else :search-files)))

(defmethod search-outcome :path-error [{:keys [path-error]}]
  (error-result path-error))

(defmethod search-outcome :missing-paths [{:keys [missing]}]
  (missing-paths-error missing))

(defmethod search-outcome :empty-search [{:keys [paths]}]
  (empty-search-error paths))

(defn- zero-hit-context
  [{:keys [scope scope-source explicit? params filters]} total]
  {:hit-count total
   :scope scope
   :scope-source (when-not explicit? scope-source)
   :name-pattern (:name-pattern params)
   :match-mode (:match-mode filters)})

(defn- grep-response
  "Build the exact public map; optional keys stay present with nil values."
  [{:keys [params paths filters scope scope-source files]}
   {:keys [total limit hits hint]}]
  (let [{:keys [form-type name-pattern arity ns-pattern]} params]
    {:command "structural-grep"
     :paths paths
     :ns-pattern (when ns-pattern (str ns-pattern))
     :form-type form-type
     :name-pattern (when name-pattern (str name-pattern))
     :match-mode (:match-mode filters)
     :arity arity
     :scope (when scope (str scope))
     :scope-source scope-source
     :file-count (count files)
     :limit limit
     :total total
     :truncated? (> total limit)
     :count (count hits)
     :hint hint
     :matches hits}))

(defn- promote-search-results
  "Cap the collected hits and promote them to the response boundary data."
  [{:keys [filters files limit] :as plan}]
  (let [all-hits (struct-grep/search-files (assoc filters :paths files))
        total (count all-hits)]
    {:all-hits all-hits
     :total total
     :limit limit
     :hits (vec (take limit all-hits))
     :hint (scope-hint/zero-hit-hint (zero-hit-context plan total))}))

(defmethod search-outcome :search-files [plan]
  (text-result (grep-response plan (promote-search-results plan))))

(defmethod search-outcome :default [_]
  (throw (ex-info "Unknown structural-grep outcome" {:error :unknown-grep-outcome})))

(defn- run-grep-query
  [query]
  (search-outcome (collect-search-plan query)))

(defn handle-structural-grep
  "AST-aware structural grep: walk top-level forms, filter by ns-pattern /
   form-type / name-pattern / arity.

   Params:
     :ns-pattern   str        - EXACT literal namespace by default (NOT a
                                prefix, unlike carto_search); use :match-mode
                                :glob or :regex for fuzzy matching, e.g.
                                \"parent.ns.*\" with :glob to reach children.
                                A bare, literal namespace is resolved to its
                                indexed file(s) via the carto index and ONLY
                                those are scanned - never the whole tree.
     :paths        [str]|str  - files or directories; nonexistent entries are
                                a loud error, never a silent 0
     :file         str        - single-file shortcut
     :form-type    kw|str|coll - canonical types (:ns :defn :defn- :def
                                 :defprotocol :defmulti :defmethod :defmacro
                                 :defrecord :deftype) PLUS any def-prefixed
                                 macro head as itself (:deftest :defonce
                                 :defspec ...) - classification is open
     :name-pattern str        - literal exact string by default; use
                                :match-mode :glob|:regex for pattern matching
     :match-mode   literal|glob|regex - applies to string name/ns/dispatch
                                patterns; omitted means literal
     :arity        int|coll|'variadic'

   Returns {:count n :file-count n :scope s :scope-source kw :hint str-or-nil
            :matches [{:file :line :col :form-type :name :arities :match-str}]}.
   :scope-source is :explicit or :derived-from-cwd; on a zero-hit result :hint
   names every reason the 0 may answer a different question than the one asked.

   A :pattern or :query (never both) is answered by `route-ast-param`: an
   s-expression runs as structural-search, identifier text as a name filter,
   anything else is refused. A routed answer carries
   `:routed {:from :to ...}`; an unrouted one carries no :routed."
  [params]
  (cond
    (and (ast-value? (:pattern params)) (ast-value? (:query params)))
    (error-result
     (str "structural-grep was given both :pattern and :query; they are two readings of "
          "one search. Send one: an s-expression or a form name as :pattern. Nothing was "
          "searched."))

    (ast-param params)
    (let [[ast-key v] (ast-param params)]
      (route-ast-param ast-key v params))

    :else
    (let [query (collect-grep-query params)]
      (or (grep-query-error query)
          (run-grep-query query)))))


(defn handle-try-finally-scan
  "Detect (try ... (finally ...)) forms in a file and suggest rewrites
   to `with-open` or `hive-dsl.resource/with-resource`. Pure analysis —
   does NOT modify the file.

   Params: {:file str (required, absolute path)}

   Returns [{:file :line :col :old-body-str :suggestion}] where suggestion
   is {:new-body :confidence :kind :reason}."
  [{:keys [file]}]
  (if (str/blank? file)
    (error-result "Provide :file — absolute file path")
    (let [hits (try-finally/scan-file-for-finally {:file file})]
      (text-result {:command     "try-finally-scan"
                    :file        file
                    :count       (count hits)
                    :suggestions hits}))))

(defn- header-route
  "The answer for a header verb on a non-Clojure `file`: the language tier's
   `:imports` route (`foreign-ops/header-edit`), or a refusal by name when no
   tier claims the extension and the Clojure reader does not read it. nil
   for a file the Clojure path owns."
  [command op params]
  (or (foreign-ops/header-edit command op params)
      (when-let [msg (route/no-tier-message command (:file params) nil)]
        (error-result msg {:reason :no-tier}))))

(defn handle-ensure-require
  "Idempotently add a :require to a file's ns form.

   Safe to call repeatedly — no-op if target ns already required. Uses
   rewrite-clj directly, does NOT diff existing :as / :refer (matches by
   namespace symbol only).

   A file a language tier claims never reaches the Clojure reader: it is
   routed to the tier's `:imports` entry, or refused by name
   (`header-route`). `:preview?` answers the planned content and writes
   nothing, on every path.

   Auto-sync: on a write the handler dispatches a `:file/write` event
   (requester `:carto-ensure-require`) so the carto-propagate
   interceptor re-indexes the changed file without a manual `sync`
   call.

   Params: {:file str :ns str :as str|nil :refer [str]|nil :preview? bool}"
  [{:keys [file ns as refer preview?] :as params}]
  (cond
    (str/blank? file)
    (error-result "Provide :file — absolute file path")

    (str/blank? ns)
    (error-result "Provide :ns — namespace to require")

    :else
    (or (header-route "ensure-require" :ensure-require
                      (assoc params :preview? (preview-flag preview?)))
        (let [refer-vec (cond
                          (nil? refer)        nil
                          (sequential? refer) (vec refer)
                          (string? refer)     [refer]
                          :else               nil)]
          (if (preview-flag preview?)
            (let [planned (hive-validate/ensure-require {:file file :ns ns :as as :refer refer-vec})]
              (if (:error planned)
                (error-result (:error planned))
                (text-result {:command     "ensure-require"
                              :ok          true
                              :preview?    true
                              :file        file
                              :ns          ns
                              :changed?    (boolean (:changed? planned))
                              :reason      (:reason planned)
                              :new-content (:new-content planned)})))
            (let [result (file-ops/ensure-require-in-file
                          {:file file :ns ns :as as :refer refer-vec})]
              (if (:error result)
                (error-result (:error result))
                (do
                  (dispatch-write-event! file :carto-ensure-require)
                  (text-result (assoc result :command "ensure-require"))))))))))

(def ^:private ns-edit-op-order
  [:add-require :remove-require :rename-require
   :add-import :remove-import :add-refer :remove-refer])

(def ^:private ns-edit-param-order
  [:ns :as :refer :new-ns :new-as :symbol :class])

(def ^:private ns-edit-op-contracts
  {:add-require
   {:required [:ns]
    :optional [:as :refer]
    :usage "add-require expects :ns (+ optional :as, :refer)"}

   :remove-require
   {:required [:ns]
    :optional []
    :usage "remove-require expects :ns"}

   :rename-require
   {:required [:ns :new-ns]
    :optional [:new-as]
    :usage "rename-require expects :ns + :new-ns (+ optional :new-as)"}

   :add-import
   {:required [:class]
    :optional []
    :usage "add-import expects :class"}

   :remove-import
   {:required [:class]
    :optional []
    :usage "remove-import expects :class"}

   :add-refer
   {:required [:ns :symbol]
    :optional []
    :usage "add-refer expects :ns + :symbol"}

   :remove-refer
   {:required [:ns :symbol]
    :optional []
    :usage "remove-refer expects :ns + :symbol"}})

(def ^:private ns-edit-param-owner
  {:ns     "require/refer operations"
   :as     "add-require"
   :refer  "add-require"
   :new-ns "rename-require"
   :new-as "rename-require"
   :symbol "add-refer/remove-refer"
   :class  "add-import/remove-import"})

(defn- ns-edit-param-supplied?
  [params k]
  (and (contains? params k)
       (let [v (get params k)]
         (and (some? v)
              (not (and (string? v) (str/blank? v)))))))

(defn- valid-ns-edit-param?
  [k v]
  (if (= :refer k)
    (or (and (string? v) (not (str/blank? v)))
        (and (sequential? v)
             (every? #(and (string? %) (not (str/blank? %))) v)))
    (and (string? v) (not (str/blank? v)))))

(defn- param-list
  [ks]
  (str/join "/" (map #(str ":" (name %)) ks)))

(defn- unexpected-param-hint
  [unexpected]
  (->> unexpected
       (group-by ns-edit-param-owner)
       (map (fn [[owner params]]
              (str (param-list params)
                   (if (= 1 (count params)) " is" " are")
                   " for " owner)))
       (str/join "; ")))

(defn validate-ns-edit-params
  "Return nil when params satisfy the selected ns-edit operation contract.
   Otherwise return a JSON-ready, typed diagnostic without touching the file.
   A param no ns-edit op reads is refused (`ns-edit-guard/unknown-params`)."
  [{:keys [op] :as params}]
  (let [op-kw    (coerce-op op)
        contract (get ns-edit-op-contracts op-kw)
        unknown  (when contract
                   (ns-edit-guard/unknown-params-diagnostic
                    op-kw (ns-edit-guard/unknown-params ns-edit-param-order params)
                    (into ns-edit-guard/meta-params
                          (concat (:required contract) (:optional contract)))))]
    (cond
      (nil? op)
      {:error "Provide :op - add-require/remove-require/rename-require/add-import/remove-import/add-refer/remove-refer"
       :error-type :carto/ns-edit-missing-op
       :supported ns-edit-op-order}

      (nil? contract)
      {:error (str "Unknown ns-edit :op " (pr-str op)
                   "; expected one of " (str/join ", " (map name ns-edit-op-order)))
       :error-type :carto/ns-edit-unknown-op
       :op op
       :supported ns-edit-op-order}

      unknown
      unknown

      :else
      (let [{:keys [required optional usage]} contract
            allowed    (set (concat required optional))
            supplied   (filterv #(ns-edit-param-supplied? params %) ns-edit-param-order)
            missing    (filterv #(not (ns-edit-param-supplied? params %)) required)
            unexpected (filterv #(and (not (contains? allowed %))
                                      (ns-edit-param-supplied? params %))
                                ns-edit-param-order)
            invalid    (filterv #(and (contains? allowed %)
                                      (ns-edit-param-supplied? params %)
                                      (not (valid-ns-edit-param? % (get params %))))
                                ns-edit-param-order)]
        (when (or (seq missing) (seq unexpected) (seq invalid))
          {:error (str usage
                       (when (seq missing)
                         (str "; missing " (param-list missing)))
                       (when (seq unexpected)
                         (str "; " (unexpected-param-hint unexpected)))
                       (when (seq invalid)
                         (str "; invalid value for " (param-list invalid))))
           :error-type :carto/ns-edit-invalid-params
           :op op-kw
           :required required
           :optional optional
           :supplied supplied
           :missing missing
           :unexpected unexpected
           :invalid invalid})))))

(defn- ns-edit-request
  "The `ns-form/edit-ns-file!` request the MCP params name: blank values
   dropped, :refer as a vector, :op a keyword, :preview? a boolean."
  [{:keys [file op ns as refer new-ns new-as symbol class preview?]}]
  (let [refer-vec (cond
                    (nil? refer)        nil
                    (sequential? refer) (vec refer)
                    (string? refer)     [refer]
                    :else               nil)]
    (cond-> {:file file :op (coerce-op op) :preview? (preview-flag preview?)}
      (not (str/blank? ns))     (assoc :ns ns)
      (not (str/blank? as))     (assoc :as as)
      refer-vec                 (assoc :refer refer-vec)
      (not (str/blank? new-ns)) (assoc :new-ns new-ns)
      (not (str/blank? new-as)) (assoc :new-as new-as)
      (not (str/blank? symbol)) (assoc :symbol symbol)
      (not (str/blank? class))  (assoc :class class))))

(defn handle-ns-edit
  "Edit ns form: add/remove/rename require, import, refer.

   The ns form is located the way `carto move-ns` locates it, so one beneath
   reader metadata (`^{:nextjournal.clerk/visibility {:code :hide}} (ns …)`,
   `^:a ^:b (ns …)`) is edited where it stands; see
   `ns-form/edit-ns-file!`.

   A file a language tier claims never reaches the Clojure reader: it is
   routed to the tier's `:imports` entry, or refused by name
   (`header-route`).

   Auto-sync: on a non-preview edit that CHANGED the file the handler
   dispatches a `:file/write` event (requester `:carto-ns-edit`) so the
   carto-propagate interceptor re-indexes the changed file without a
   manual `sync` call.

   The read-modify-write holds the file's carto lock
   (`ns-edit-guard/locked-ns-edit!`), and a require of the file's own
   namespace is refused.

   Params: {:file str (required, absolute path)
            :op str|kw (required) — one of:
              add-require remove-require rename-require
              add-import  remove-import
              add-refer   remove-refer
            :ns str          ; require/refer target
            :as str          ; require alias (add-require)
            :refer [str]     ; refer list (add-require)
            :new-ns str      ; rename-require target
            :new-as str      ; rename-require new alias
            :symbol str      ; symbol for add/remove-refer
            :class str       ; FQ class for add/remove-import
            :preview? bool   ; read by `preview-flag`: \"false\" writes}
   Any other param is refused."
  [{:keys [file] :as params}]
  (cond
    (str/blank? file)
    (error-result "Provide :file — absolute file path")

    :else
    (or (header-route "ns-edit" (coerce-op (:op params))
                      (assoc params :preview? (preview-flag (:preview? params))))
        (if-let [invalid (validate-ns-edit-params params)]
          (text-result invalid)
          (let [{:keys [preview?] :as request} (ns-edit-request params)
                result (ns-edit-guard/locked-ns-edit! ns-form/edit-ns-file! request)]
            (if (:error result)
              (error-result (:error result))
              (do
                (when (and (not preview?) (:changed? result))
                  (dispatch-write-event! file :carto-ns-edit))
                (text-result (assoc result :command "ns-edit")))))))))

(defn coerce-pattern
  "Accept a pattern as either a Clojure form (already-data) or source text.
   Drone callers via MCP pass strings; direct Clojure callers pass forms.
   Text goes through `pattern-source/parse-source-pattern`, which keeps reader
   syntax explicit (`#(…)` matches only a fn literal) and throws ex-info
   naming the reason for syntax a pattern refuses."
  [p]
  (ps/parse-source-pattern p))

(defn coerce-arity
  "Accept arity as int, :variadic, string (parses int or 'variadic'), or
   coll of any of the above. Returns int, :variadic, set, or nil."
  [a]
  (cond
    (nil? a)           nil
    (integer? a)       a
    (keyword? a)       a
    (string? a)        (if (= a "variadic")
                         :variadic
                         (or (rescue nil
                               (Integer/parseInt a))
                             nil))
    (and (coll? a)
         (not (map? a))) (let [vs (keep coerce-arity a)]
                           (when (seq vs) (set vs)))
    :else              nil))

(defn coerce-limit
  "Coerce :limit to a positive int result cap. Accepts int or string; an
   omitted, non-positive, or unparseable value yields the default cap (50),
   so structural-grep NEVER returns an unbounded result — an uncapped grep
   over a whole scope blew the tool-result token budget."
  [v]
  (cond
    (nil? v)     50
    (integer? v) (if (pos? v) v 50)
    (string? v)  (let [n (rescue nil (Integer/parseInt (str/trim v)))]
                   (if (and n (pos? n)) n 50))
    :else        50))

(defn coerce-name-pattern
  "Pass strings/symbols through unchanged. Regex parsing of '/foo/'
   strings happens inside `structural-grep/compile-name-matcher` —
   handler stays free of the java regex API per carto AST-only rule."
  [p]
  (cond
    (nil? p)     nil
    (string? p)  p
    (symbol? p)  p
    :else        nil))

(defn coerce-match-mode
  "Coerce the structural-grep string/keyword selector. Invalid values are
   intentionally omitted so the core matcher takes its safe literal default;
   schema validation remains responsible for surfacing bad MCP input."
  [mode]
  (let [mode* (cond
                (keyword? mode) mode
                (string? mode)  (keyword (str/replace mode #"^:" ""))
                :else           nil)]
    (when (contains? #{:literal :glob :regex} mode*) mode*)))

(defn coerce-op
  "Coerce :op to keyword. Accepts kw or string with optional leading ':'."
  [v]
  (cond
    (keyword? v) v
    (string? v)  (keyword (str/replace v #"^:" ""))
    :else        nil))

(defn- dispatch-write-event!
  "Fire-and-forget :file/write dispatch, through `write-seam/ensured` so a
   handler a hot reload dropped is re-registered first. carto-propagate then
   runs auto-sync without a manual `sync`. Best-effort: the write already
   happened, so an event-bus failure never reaches the caller."
  [file requester]
  (when-let [dispatch (write-seam/ensured
                       (try (requiring-resolve 'hive.events/dispatch-sync)
                            (catch Throwable _no-event-core nil)))]
    (try
      (dispatch [:file/write {:path file :requester requester}])
      (catch Throwable _best-effort-reindex nil))))

;; =============================================================================
;; Contracts. Handlers answer MCP text results; the pure helpers carry their
;; own value schemas. Pools keep generated params on the branches the
;; routers read: s-expression text, identifier text, prose, regex syntax.
;; =============================================================================

(def McpResult
  "An MCP text content block (`text-result` / `error-result`)."
  [:map [:type [:= "text"]] [:text :string]])

(def AstText
  "What a caller sends as :pattern / :query."
  [:or
   [:string {:gen/elements ["(foo ?x)" "[a b]" "foo-bar" "my.ns/f" ":ns/kw"
                            "two words" "^a|b$" "" "   " "(unbalanced" "$$$" "{:k ?v}"]}]
   :nil :keyword])

(def GrepParams
  "structural-grep / structural-search params, as far as the routers read them."
  [:map
   [:pattern {:optional true} AstText]
   [:query {:optional true} AstText]
   ;; Filters arrive as whatever the MCP wire carries (an :arity \"1\", a
   ;; :form-type keyword or string, a coll), so their domain is :any; the
   ;; pools only steer generation onto both the set and the blank branch.
   [:name-pattern {:optional true} [:any {:gen/elements ["f" "" nil]}]]
   [:form-type {:optional true} [:any {:gen/elements [:defn "defn" nil]}]]
   [:arity {:optional true} [:any {:gen/elements [1 "1" nil]}]]
   [:ns-pattern {:optional true} [:any {:gen/elements ["a.b" nil]}]]
   [:limit {:optional true} :any]])

(def Classified
  "`classify-ast-param` verdict."
  [:or
   [:map [:route [:= :structural-search]] [:pattern :any]]
   [:map [:route [:= :name-pattern]] [:name-pattern :string] [:match-mode [:= "regex"]]]
   [:map [:route [:= :refuse]] [:message :string]]])

(def SearchAnswer
  "A structural-search answer map, or an {:error msg}."
  [:or [:map [:error :string]]
   [:map [:command :string] [:count [:int {:min 0}]] [:matches [:sequential :any]]]])

(def NsEditDiagnostic
  "`validate-ns-edit-params` refusal."
  [:map [:error :string] [:error-type :keyword]])

(m/=> structural-search-answer [:=> [:cat map?] SearchAnswer])
(m/=> handle-structural-search [:=> [:cat map?] McpResult])
(m/=> ast-value? [:=> [:cat :any] :boolean])
(m/=> ast-param [:=> [:cat GrepParams] [:maybe [:tuple [:enum :pattern :query] :any]]])
(m/=> sexp-text? [:=> [:cat :any] :boolean])
(m/=> segment-wildcards [:=> [:cat :any] :any])
(m/=> regex-source? [:=> [:cat :any] :boolean])
(m/=> name-route [:=> [:cat :any] [:maybe [:map [:name-pattern :string] [:match-mode [:= "regex"]]]]])
(m/=> form-filters [:=> [:cat GrepParams]
                    [:vector [:enum :name-pattern :form-type :arity :ns-pattern]]])
(m/=> with-routed [:=> [:cat McpResult map?] McpResult])
(m/=> limit-matches [:=> [:cat SearchAnswer [:int {:min 1}]] SearchAnswer])
(m/=> classify-ast-param [:=> [:cat [:enum :pattern :query] AstText GrepParams] Classified])
(m/=> route-ast-param [:=> [:cat [:enum :pattern :query] :any map?] McpResult])
(m/=> handle-structural-grep [:=> [:cat map?] McpResult])
(m/=> handle-try-finally-scan [:=> [:cat map?] McpResult])
(m/=> handle-ensure-require [:=> [:cat map?] McpResult])
(m/=> validate-ns-edit-params [:=> [:cat map?] [:maybe NsEditDiagnostic]])
(m/=> handle-ns-edit [:=> [:cat map?] McpResult])
(m/=> coerce-pattern [:=> [:cat :any] :any])
;; `integer?`, not :int: a BigInt arity passes through as given.
(m/=> coerce-arity [:=> [:cat :any] [:maybe [:or [:fn integer?] :keyword [:set [:or [:fn integer?] :keyword]]]]])
(m/=> coerce-limit [:=> [:cat :any] [:int {:min 1}]])
(m/=> coerce-name-pattern [:=> [:cat :any] [:maybe [:or :string :symbol]]])
(m/=> coerce-match-mode [:=> [:cat :any] [:maybe [:enum :literal :glob :regex]]])
(m/=> coerce-op [:=> [:cat :any] [:maybe :keyword]])
