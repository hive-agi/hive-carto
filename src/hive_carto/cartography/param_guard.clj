;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.param-guard
  "Search params are CLOSED: a param the command does not read either maps to
   the one it meant, or the call is refused with an error naming the right one.

   A misspelled param used to be dropped, and the search ran over the default
   scope as though the caller had asked for that. `project_id` meant `scope`
   and answered from hive-mcp; `namespace` meant `ns-pattern` and filtered
   nothing.

   Pure: `check` takes the accepted key set and the params and answers
   `{:ok params'}` or `{:error msg :unknown [...]}`."
  (:require [clojure.string :as str]
            [hive-carto.cartography.search-queries :as sq]))

(def scope-aliases
  "Params that NAME a scope. Folded onto `:scope` when the caller gave none."
  #{:project-id :project :project-scope :workspace-id})

(def suggestions
  "Unknown param -> the param that does what the caller most likely meant."
  {:namespace    :ns-pattern
   :ns           :ns-pattern
   :name         :name-pattern
   :symbol       :name-pattern
   :type         :form-type
   :kind         :form-type
   :max-results  :limit
   :max_results  :limit
   :q            :query
   :text         :query
   :mode         :modes
   :path         :scope
   :dir          :directory
   :root         :directory
   :after-qn     :after
   :before-qn    :before
   :content      :new-body})

(defn canonical-key
  "The key `normalize-params` folds `k` onto: trailing `_` -> `?`, inner `_`
   -> `-`. A key already canonical is returned unchanged."
  [k]
  (let [n  (name k)
        n' (cond-> n
             (and (str/ends-with? n "_") (> (count n) 1))
             (-> (subs 0 (dec (count n))) (str "?")))
        n' (str/replace n' "_" "-")]
    (keyword (namespace k) n')))

(defn- blank? [v] (or (nil? v) (and (string? v) (str/blank? v))))

(defn- fold-scope-alias
  "Fold scope-naming aliases onto `:scope`. Answers {:ok params} or {:error}."
  [params]
  (let [given (into {}
                    (keep (fn [[k v]]
                            (let [c (canonical-key k)]
                              (when (and (contains? scope-aliases c) (not (blank? v)))
                                [k v]))))
                    params)
        vals  (distinct (map (comp str/trim str) (vals given)))
        clean (apply dissoc params (keys given))]
    (cond
      (empty? given)
      {:ok params}

      (< 1 (count vals))
      {:error (str "Conflicting scope params " (pr-str (vec (keys given)))
                   ". Pass ONE `scope`.")}

      (and (not (blank? (:scope params)))
           (not= (str/trim (str (:scope params))) (first vals)))
      {:error (str "`scope` is " (pr-str (:scope params)) " but "
                   (pr-str (key (first given))) " is " (pr-str (first vals))
                   ". They name different scopes; pass only `scope`.")}

      :else
      {:ok (assoc clean :scope (or (when-not (blank? (:scope params)) (:scope params))
                                   (first vals)))
       :mapped (into {} (map (fn [k] [k :scope])) (keys given))})))

(defn check
  "Validate `params` against `accepted` (set of canonical keyword keys).

   Scope aliases are folded onto `:scope` first. A key whose value is blank
   (nil or a blank string) is dropped: it carries no request. Every remaining
   key whose canonical spelling is not in `accepted` is reported. The error
   names each unknown key with its likely replacement, lists the accepted
   ones, and ends with `outcome` (default \"Nothing was searched.\")."
  ([accepted params]
   (check accepted params "Nothing was searched."))
  ([accepted params outcome]
   (let [params (into {} (remove (comp blank? val)) params)
         {:keys [ok error mapped]} (fold-scope-alias params)]
     (if error
       {:error error}
       (let [unknown (->> (keys ok)
                          (remove #(contains? accepted (canonical-key %)))
                          (sort-by str)
                          vec)]
         (if (seq unknown)
           {:error (str "Unknown param" (when (< 1 (count unknown)) "s") " "
                        (str/join ", "
                                  (map (fn [k]
                                         (if-let [s (get suggestions (canonical-key k))]
                                           (str (name k) " (did you mean `" (name s) "`?)")
                                           (name k)))
                                       unknown))
                        ". Accepted: "
                        (str/join ", " (sort (map name accepted)))
                        ". " outcome)
            :unknown (mapv name unknown)}
           (cond-> {:ok ok}
             (seq mapped) (assoc :mapped mapped))))))))

(def search-accepted
  "Params carto_search and carto_multi_search read. carto_search delegates a
   `:query` call to multi-search, so the two commands share one set."
  #{:scope :scopes :directory :scope-source
    :query :queries :pattern :modes :kg-rank? :weights
    :ns-pattern :name-pattern :form-type :visibility :lang :code-only?
    :limit :verbose :timeout :timeout-ms :select})

(def rewrite-accepted
  "Params `rewrite` reads, Clojure and foreign tier, in canonical spelling.
   `:dry-run?` / `:dry-run` are aliases of `:preview?`. File targeting uses
   `:paths` (a vector) or `:in-file` (a glob), not singular path keys; those
   are rejected at this boundary rather than advertised as accepted."
  #{:scope :directory :scope-source :timeout :timeout-ms :select
    :pattern :to :guard
    :preview? :dry-run? :dry-run
    :in-file :paths :ns-in :ns-not-in :lang :qn :function
    :skip-qns :ensure-require
    :all-files? :all-files
    :skip-verify? :skip-verify :verify?
    :allowed-new-edges :allowed-missing-requires
    :allowed-orphaned-reexports :allowed-removed-edges
    :skip-tests? :reindex?})

(def closed-commands
  "Canonical command -> the param set it accepts. A command absent here is
   not checked. Insert-form admits every preview and reindex spelling read
   at its boundary; a misspelled :content suggests :new-body instead."
  {"carto_search"       search-accepted
   "carto_multi_search" search-accepted
   "rewrite"            rewrite-accepted
   "insert-form"        #{:file :new-body :after :before :qn :anchor :function
                          :position :target-line :scope :directory :scope-source
                          :preview? :preview :dry-run :dry-run? :dryRun :reindex?
                          :timeout :timeout-ms :select}})

(def ^:private refusal-outcome
  "Canonical command -> the sentence that closes its refusal."
  {"rewrite" "Nothing was written."
   "insert-form" "Nothing was inserted."})

(def multi-search-only
  "Params only multi-search reads. A carto_search that carries a query (a
   non-blank `:query`, or `:queries` by `search-queries/some-query?`) hands
   them on; a tag search refuses them."
  #{:pattern :queries :modes :kg-rank? :weights})

(def ^:private tag-search-outcome
  (str "`pattern`, `queries`, `modes`, `kg-rank?` and `weights` are read only with a "
       "non-blank `query` or `queries` (carto_multi_search); for a name filter use `name-pattern` "
       "(\"/re/\" for regex). Nothing was searched."))

(def closed-values
  "Canonical command -> {param #{accepted string values}}. A value outside the
   set is refused instead of being swapped for a default: `read-file
   mode=outline` used to answer a whole-file `auto` read."
  {"read-file" {:mode #{"auto" "full" "minimal" "raw"}}})

(defn- value-name [v]
  (cond (keyword? v) (name v)
        (string? v)  (str/trim v)
        :else        v))

(defn check-values
  "Refuse a closed-value param of `command` holding a value outside its set.
   Blank values carry no request and pass. Answers nil or `{:error :invalid}`."
  [command params]
  (when-let [spec (get closed-values command)]
    (let [bad (->> spec
                   (keep (fn [[k allowed]]
                           (let [v (some (fn [[pk pv]] (when (= k (canonical-key pk)) pv)) params)]
                             (when-not (or (blank? v) (contains? allowed (value-name v)))
                               [k v allowed]))))
                   (sort-by (comp str first))
                   vec)]
      (when (seq bad)
        {:error (str (str/join "; "
                               (map (fn [[k v allowed]]
                                      (str "Unknown " (name k) " " (pr-str (value-name v))
                                           ". Valid: " (str/join ", " (sort allowed))))
                                    bad))
                     ". Nothing was run.")
         :invalid (into {} (map (fn [[k v]] [(name k) (value-name v)])) bad)}))))

(defn guard-command
  "`check` for `command` when its params are closed, else `{:ok params}`.
   A carto_search with neither a non-blank `:query` nor a query in
   `:queries` (`search-queries/some-query?`) is a tag search and refuses the
   multi-search-only params. Closed param VALUES (`closed-values`) are
   checked first."
  [command params]
  (if-let [bad (check-values command params)]
    bad
    (if-let [accepted (get closed-commands command)]
      (if (and (= "carto_search" command) (blank? (:query params))
               (not (sq/some-query? (:queries params))))
        (check (apply disj accepted multi-search-only) params tag-search-outcome)
        (check accepted params (get refusal-outcome command "Nothing was searched.")))
      {:ok params})))
