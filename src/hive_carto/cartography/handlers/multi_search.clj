;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.multi-search
  "Boundary handler for the `carto_multi_search` codebase-map command.

   Thin facade over `cartography.multi-search/multi-search` (Pipeline): param
   coercion + a usage guard + the MCP text-result envelope. All ranking /
   merging / fan-out lives in the pure pipeline."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int coerce-string-vec coerce-bool]]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.staleness :as staleness]
            [hive-carto.cartography.handlers.answer-rows :as answer-rows]
            [hive-carto.cartography.handlers.overlay-rows :as overlay]
            [hive-carto.cartography.handlers.answer-compact :as compact]
            [hive-carto.cartography.scope-path :as scope-path]
            [hive-carto.cartography.search-queries :as sq]))

(defn- coerce-pattern
  "Accept an EDN AST pattern as a Clojure form (direct callers) or an EDN
   string (MCP/drone callers). Blank/nil → nil. Unparseable string → nil."
  [p]
  (cond
    (nil? p)    nil
    (string? p) (when-not (str/blank? p) (r/rescue nil (edn/read-string p)))
    :else       p))

(defn- blank-str? [v] (or (nil? v) (and (string? v) (str/blank? v))))

(defn- path-root
  "An absolute-path scope names its own root (trailing slashes trimmed), so a
   sub-path scope answers for the sub-path and not for the project holding it.
   nil for any other scope."
  [s]
  (when (anchor/absolute? s)
    (loop [p s]
      (if (and (> (count p) 1) (str/ends-with? p "/")) (recur (subs p 0 (dec (count p)))) p))))

(defn scope-root-anchor
  "`a` with absolute-path scopes rooted at themselves (`path-root`)."
  [a]
  (reify anchor/IPathAnchor
    (-root [_ s] (or (path-root s) (anchor/-root a s)))
    (-exists? [_ p] (anchor/-exists? a p))))

(def ^:private search-basis
  "indexed forms whose file lies under a requested scope root")

(defn search-answer
  "The row part of a search answer, held to the scopes the caller asked for.

   Input `{:anchor :scopes :rows :verbose? :rebase}`: `:anchor` is the
   IPathAnchor port (default `anchor/*anchor*`), `:scopes` the requested
   scopes, `:rows` the ranked rows, `:rebase` `(fn [rows scope])` moving
   unchanged parent rows into a worktree scope (default
   `overlay/rebase-into-worktree`).

   A row's home is its own `:scope` when that was requested, else the only
   requested scope. Rows are rebased into their home, then
   `rows-under-scope-roots` keeps those under the home's root (or, with no
   home, under any requested root), so a parent@branch overlay never answers
   with a sibling tree's rows and a sub-path scope never answers from outside
   it. Rows in a worktree copy below their root (`.worktrees`,
   `.claude/worktrees`, `*-wt`) are then dropped, and test code too, as
   `:copy-filter` (`answer-rows/copy-filter`) asks; the counts land in
   `:dropped` as `:worktree-copies` and `:tests`. A kept row is relabelled
   with the requested scope whose root holds it. Row order is preserved.

   Answers `anchor/locatable-response` plus `:count`, `:dropped` when rows
   were dropped (verbose too), and `:checked` (`answer-checks`) in both
   modes. Pure given its ports."
  [{:keys [anchor scopes rows verbose? rebase copy-filter]
    :or   {rebase overlay/rebase-into-worktree}}]
  (let [a       (anchor/memo-anchor (scope-root-anchor (or anchor anchor/*anchor*)))
        scopes  (into [] (comp (filter string?) (remove str/blank?) (distinct)) scopes)
        asked   (set scopes)
        roots   (into [] (keep (fn [s] (when-let [r (anchor/-root a s)] [s r]))) scopes)
        root-by (into {} roots)
        home-of (fn [row] (cond (contains? asked (:scope row)) (:scope row)
                                (= 1 (count scopes))           (first scopes)))
        indexed (map-indexed (fn [i row] (assoc row ::i i)) rows)
        rebased (->> (group-by home-of indexed)
                     (mapcat (fn [[home rs]] (if home (rebase (vec rs) home) rs)))
                     (sort-by ::i)
                     (mapv #(dissoc % ::i)))
        root-of (fn [row] (if-let [h (home-of row)] (get root-by h) (map second roots)))
        {admitted :rows dropped :dropped} (answer-rows/rows-under-scope-roots root-of rebased)
        one-root (fn [row] (let [r (root-of row)]
                             (if (string? r)
                               r
                               (some #(when (answer-rows/under-dir? % (:file row)) %) r))))
        {kept :rows copies :dropped} (scope-path/exclude-copies one-root admitted
                                                               (or copy-filter {}))
        dropped (merge dropped copies)
        label   (fn [row]
                  (let [f (some-> (:file row) str)
                        h (home-of row)
                        s (when (anchor/absolute? f)
                            (or (when (answer-rows/under-dir? (get root-by h) f) h)
                                (some (fn [[s r]] (when (answer-rows/under-dir? r f) s)) roots)))]
                    (cond-> row s (assoc :scope s))))
        resp    (anchor/locatable-response a (first scopes) (mapv label kept) (boolean verbose?))]
    (assoc resp
           :count (count (:results resp))
           :dropped dropped
           :checked (answer-rows/answer-checks {:rows    (:results resp)
                                                :dropped dropped
                                                :basis   search-basis}))))

(def coerce-queries
  "`search-queries/coerce-queries`: `:queries` as distinct non-blank strings."
  #'sq/coerce-queries)

(defn request-queries
  "The query vector a boundary request carries: `:query` (a string) then the
   `coerce-queries` reading of `:queries`, distinct and non-blank
   (`ms/query-vec`). carto_search delegates to multi-search exactly when it
   is non-empty."
  [{:keys [query queries]}]
  (ms/query-vec {:query (when (string? query) query) :queries (coerce-queries queries)}))

(def max-queries
  "Most query strings one multi-search call may carry (`:query` plus
   `:queries`); each is one semantic-leg run per scope."
  8)

(defn handle-multi-search
  "Multi-scope, multi-modal carto search — structural + semantic + KG-aware,
   spanning many scopes in one call. Replaces ad-hoc cross-project ripgrep
   sweeps.

   Params:
     :scopes      [str]  — project-ids / abs paths (multi-project fan-out)
     :scope       str    — single scope (convenience; folded into :scopes)
     :query       str    — natural-language → semantic mode
     :queries     [str]  — several :query runs in one call, merged and re-ranked;
                           `:per-query` reports each one's hit count
     :pattern     str    — EDN AST pattern → structural mode
     :ns-pattern  str    — tag-mode namespace filter (prefix / glob)
     :name-pattern str   — tag-mode name filter (exact or /regex/)
     :form-type   str    — :defn / :def / :defprotocol / ...
     :visibility  str    — public | private
     :lang        str    — clj | cljs | cljc | cljel
     :modes       [str]  — explicit mode override (tag/semantic/structural)
     :limit       int    — max ranked results (default 50)
     :kg-rank?    bool   — enrich top hits with KG caller-count centrality
     :select      [str]  — keep only these row keys (e.g. [\"qn\" \"file\" \"line\"])
     :include-worktrees bool — keep rows from worktree copies below a scope root
                           (.worktrees, .claude/worktrees, *-wt); default false
     :exclude-tests bool  — drop rows from test code; default false
     :verbose     bool   — return the full MultiHit rows and envelope

   At least one of :query / :pattern / :ns-pattern / :name-pattern /
   :form-type / :visibility must be supplied (prevents whole-index dumps).

   Rows are COMPACT and LOCATABLE by default: nil fields, :ns/:name (in :qn),
   ranking internals and a single shared :scope dropped, `:file` relative to
   the row's scope root, each root stated once under `:roots`.

   Response (text-result):
     {:command   \"carto_multi_search\"
      :count     N
      :roots     {scope root}
      :errors    [{:mode :scope :reason} ...]   ; only when non-empty
      :results   [{:qn :file :line :form-type :score :preview} ...]}
   `:verbose` adds :limit, :scopes, :modes-run and :per-mode back.
   Classpath-degraded scopes are named under :warnings even when hits exist;
   they may omit dependency definitions despite matching project sources."
  [{:keys [scope scopes query queries pattern ns-pattern name-pattern form-type
           visibility lang limit modes kg-rank? verbose select] :as params}]
  (let [scope-vec (scope-expand/expand-read-scopes
                         ;; a workspace in :scopes stands for its members
                         (into [] (distinct) (coerce-string-vec scopes)))
        mode-vec  (coerce-string-vec modes)
        lim       (or (coerce-int limit) 50)
        pat       (coerce-pattern pattern)
        verbose?  (boolean (coerce-bool verbose))
        query-vec (request-queries {:query query :queries queries})
        has-signal? (or (seq query-vec)
                        (some? pat)
                        (not (blank-str? ns-pattern))
                        (not (blank-str? name-pattern))
                        (not (blank-str? form-type))
                        (not (blank-str? visibility)))]
    (cond
      (not has-signal?)
      (error-result
       (str "Provide at least one search signal: :query (semantic), :pattern "
            "(structural EDN), or a tag filter (:ns-pattern / :name-pattern / "
            ":form-type / :visibility). Use :scopes for multi-project fan-out."))

      (< max-queries (count query-vec))
      (error-result
       (str "carto_multi_search takes at most " max-queries " queries per call (got "
            (count query-vec) "); each one is a semantic search of every scope. Split "
            "them across calls or merge related ones. Nothing was searched."))

      :else
      (let [result (ms/multi-search
                    {:scopes       (when (seq scope-vec) scope-vec)
                     :scope        scope
                     :query        (first query-vec)
                     :queries      (vec (rest query-vec))
                     :pattern      pat
                     :ns-pattern   ns-pattern
                     :name-pattern name-pattern
                     :form-type    form-type
                     :visibility   visibility
                     :lang         lang
                     :modes        mode-vec
                     :limit        lim
                     :kg-rank?     (boolean (coerce-bool kg-rank?))})
            ;; Sets do not survive JSON — expose :sources as a sorted vec.
            rows   (mapv (fn [h] (update h :sources #(vec (sort (map name %)))))
                         (:results result))
            queried (or (seq (:scopes result))
                        (seq scope-vec)
                        [(or scope (first (:scopes result)))])
            health (into {} (keep (fn [s]
                                    (when-let [h (staleness/index-health s)]
                                      (when (:degraded h) [s h])))) queried)
            warnings (vec (distinct (concat (:warnings result)
                                             (mapcat :warnings (vals health)))))
            located  (update (search-answer {:anchor   anchor/*anchor*
                                             :scopes   (vec queried)
                                             :rows     rows
                                             :verbose? verbose?
                                             :copy-filter (answer-rows/copy-filter params)})
                             :results
                             #(compact/select-row-keys
                               select (if verbose? % (compact/compact-search-rows %))))
            resp     (cond-> (merge {:command "carto_multi_search" :limit lim}
                                    result
                                    located)
                       (seq health) (assoc :index-health health)
                       (seq warnings) (assoc :warnings warnings))]
        (text-result (if verbose? resp (compact/compact-search-envelope resp)))))))
