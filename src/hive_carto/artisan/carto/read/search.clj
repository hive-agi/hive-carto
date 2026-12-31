;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.search
  "carto-search: tag query [carto ns:<pattern>] + form/vis filters."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.read-model :as read-model]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.scope-rows :as scope-rows]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.worktree.file-mask :as file-mask]))

(defn- ns-pattern->matcher
  "Turn a user-supplied ns pattern into a predicate on ns strings.
   Supports bare prefixes and simple glob with `*`; regex-style `.*`
   is normalized to a `*` wildcard, so `.*`, `*`, `.*foo.*` and `*foo*`
   all match as wildcards. A plain string without a wildcard matches by prefix.
   `=namespace` opts into literal exact matching (including `=foo*`); the
   marker applies only at the start of a namespace pattern. The two-arg form
   disables this namespace-only syntax for name glob callers."
  ([pattern] (ns-pattern->matcher pattern true))
  ([pattern exact-ns?]
   (cond
     (str/blank? pattern)
     (constantly true)

     (and exact-ns? (str/starts-with? pattern "="))
     #(= (str %) (subs pattern 1))

     (str/includes? pattern "*")
     (let [re (re-pattern
               (-> pattern
                   (str/replace ".*" "*")
                   (str/replace "." "\\.")
                   (str/replace "*" ".*")
                   (as-> s (str "^" s "$"))))]
       #(boolean (re-matches re (str %))))

     :else
     #(str/starts-with? (str %) pattern))))

(defn name-pattern-mode
  "How `pattern` will be interpreted by `name-pattern->pred`:
   :all | :regex | :glob | :exact. Public so a caller can REPORT the mode it
   searched in without re-deriving the rules — a zero from :exact means
   something different from a zero from :regex."
  [pattern]
  (cond
    (str/blank? pattern)                       :all
    (and (str/starts-with? pattern "/")
         (str/ends-with? pattern "/")
         (> (count pattern) 1))                :regex
    (str/includes? pattern "*")                :glob
    :else                                      :exact))

(defn ns-pattern-mode
  "How `pattern` will be interpreted by `ns-pattern->matcher`:
   :all | :exact | :glob | :prefix. A bare namespace is a PREFIX match, not a substring
   one — the distinction that makes `ns-pattern \"memory\"` answer 0 while
   `\"hive-mcp.memory\"` answers hundreds. An initial `=` opts into exact
   literal equality, even when the namespace contains a `*`."
  [pattern]
  (cond
    (str/blank? pattern)          :all
    (str/starts-with? pattern "=") :exact
    (str/includes? pattern "*")   :glob
    :else                         :prefix))

(defn- name-pattern->pred
  "Turn a user-supplied name pattern into `[pred exact-name-tag]`.

     * blank            -> match-all, no tag.
     * `/re/`           -> `re-find` on the raw regex, no tag.
     * contains a `*`   -> glob (same semantics as `ns-pattern->matcher`, so
                           `.*` / `*` are match-all and `.*foo.*` is contains),
                           no tag — a wildcard is NOT a stored keyword, pushing
                           `name:<pattern>` as a tag filter matches nothing.
     * otherwise        -> exact string match AND the `name:<p>` tag, which the
                           store can push down (selective, truncation-immune).

   Names carrying regex metacharacters but no wildcard (`needs-regrounding?`,
   `+`, `foo!`) stay exact + tag-pushed. A name that literally contains `*`
   (`*ctx*`) is read as a glob — it still matches itself, so this degrades to a
   superset, never to zero.

   The branch taken is named by `name-pattern-mode`; keep the two in step."
  [pattern]
  (case (name-pattern-mode pattern)
    :all   [(constantly true) nil]
    :regex (let [re (re-pattern (subs pattern 1 (dec (count pattern))))]
             [#(boolean (re-find re (str %))) nil])
    :glob  [(ns-pattern->matcher pattern false) nil]
    :exact [#(= (str %) pattern) (str "name:" pattern)]))

(def ^:private client-filter-scan-max
  "Ceiling for a client-side-filtered scroll.

   `ns-pattern` and wildcard/regex `name-pattern` cannot be pushed to the store
   (exact keyword tags only), so the whole in-scope carto set is scrolled and
   filtered in-process. Sized above the largest real scope (hive-mcp = 18.6k
   carto points; the whole collection = 116.8k) so the scan terminates on the
   store's end-of-scroll rather than on this number. The previous value —
   a hardcoded 10000 — silently truncated the scroll to an arbitrary prefix of
   qdrant point-id order, dropping most matches in any scope above it.

   Saturation is no longer silent: the result meta carries `:truncated? true`."
  200000)

(def non-code-langs
  "`lang:` tag values whose entries are data, not code."
  #{"edn"})

(def non-code-form-prefixes
  "`form:` tag prefixes whose entries are data, not code."
  ["edn-"])

(defn code-entry?
  "True unless `tags` POSITIVELY declares a non-code entry.

   Exclusion, not inclusion: an entry carrying no `lang:`/`form:` tag is kept."
  [tags]
  (let [lang (resolve/extract-tag "lang:" tags)
        form (resolve/extract-tag "form:" tags)]
    (not (or (contains? non-code-langs lang)
             (some #(and form (str/starts-with? form %)) non-code-form-prefixes)))))

(defn- entry-name
  "The fn/var name portion of an entry's `qn:` tag, or nil. The key of the
   by-name index an exact-name fallback reads instead of scrolling the scope."
  [e]
  (when-let [qn (resolve/extract-tag "qn:" (:tags e))]
    (let [i (str/last-index-of qn "/")]
      (if i (subs qn (inc i)) qn))))

(defn- exact-name-fallback
  "The exact-name read for entries that carry no `name:` tag, on ONE scope
   bucket `pids`: the read model's catalog of the bucket, indexed by name.

   It used to be a fresh untagged scroll of the whole scope (up to
   `client-filter-scan-max` rows) on EVERY call whose tagged query found
   nothing, so a find-name MISS cost seconds on a large scope while a hit
   cost milliseconds (CARTO-FINDNAME-SCOPE-COST). The catalog is scrolled at
   most once per scope write / TTL and the index once per catalog.

   `set-used-limit!` receives the limit carto-search's saturation check must
   compare the answer's count against: the answer's own count when the
   catalog is a truncated scroll (so a truncated answer is reported as such),
   else -1 (never saturated).

   -> the matching entries, or nil when the store did not answer."
  [pids name-pattern tags set-used-limit!]
  (let [cat (read-model/entries
             pids client-filter-scan-max
             #(resolve/query-memory ["carto"] nil
                                    :limit client-filter-scan-max
                                    :project-ids pids)
             resolve/query-memory)]
    (when-not (:unanswered? cat)
      (let [rows (read-model/matching
                  (get (read-model/indexed pids (:entries cat) ::by-name entry-name)
                       name-pattern [])
                  tags)]
        (set-used-limit! (if (:truncated? cat) (count rows) -1))
        rows))))

(defn- catalog-candidates
  "The catalog entries an ns- or name-filtered search can possibly keep, read
   through the read model's positional indexes instead of walking every row.

   Keys are `(str ns)` and `(str fn-name)`, exactly the strings the matchers
   test, so each matcher runs once per DISTINCT key, not once per row. An exact ns
   is one map get; a bare prefix reads only the keys from the prefix onwards
   in the sorted key set. Positions are sorted back into catalog order, so the
   result is `entries` filtered, in its own order: the per-row filter that
   follows keeps the same rows a full walk would have kept, in the same order.
   No filter -> `entries` unchanged."
  [pids entries ns-pattern name-pattern name-pred]
  (let [ns-mode (ns-pattern-mode ns-pattern)
        nm-mode (name-pattern-mode name-pattern)
        ns-pos  (when-not (= :all ns-mode)
                  (let [{:keys [by-key keys]}
                        (read-model/positional-index
                         pids entries ::by-ns
                         #(str (resolve/extract-tag "ns:" (:tags %))))]
                    (case ns-mode
                      :exact  (get by-key (subs ns-pattern 1) [])
                      :prefix (into [] (comp (take-while #(str/starts-with? % ns-pattern))
                                             (mapcat by-key))
                                    (subseq keys >= ns-pattern))
                      :glob   (let [m (ns-pattern->matcher ns-pattern)]
                                (into [] (comp (filter m) (mapcat by-key)) keys)))))
        nm-pos  (when (#{:regex :glob} nm-mode)
                  (let [{:keys [by-key keys]}
                        (read-model/positional-index
                         pids entries ::by-fn-name #(str (entry-name %)))]
                    (into [] (comp (filter name-pred) (mapcat by-key)) keys)))
        pos     (cond
                  (and ns-pos nm-pos) (let [s (set nm-pos)] (filter s ns-pos))
                  ns-pos              ns-pos
                  nm-pos              nm-pos)]
    (if pos
      (mapv #(nth entries %) (sort pos))
      entries)))

(def ^:dynamic *worktree-dirs*
  "(main dir -> [linked worktree dir ...]): the checkouts nested under a
   project's main root whose rows answer for another scope. Rebound by tests."
  (fn [main] (mapv :dir (wt/worktree-dirs-of main))))

(defn- scope-bounds
  "`scope-rows/ScopeBounds` of `pid`, roots read through `anchor/*anchor*`,
   or nil when the scope resolves to no root on this host."
  [pid]
  (let [a (anchor/memo-anchor anchor/*anchor*)]
    (scope-rows/scope-bounds pid {:root-fn      #(anchor/-root a %)
                                  :worktrees-fn *worktree-dirs*})))

(defn- canonical-scope-pids
  "Canonicalize every member of a multi-scope query before entering the budget."
  [scope-vec]
  (into []
        (comp (mapcat (fn [s]
                        (let [{:keys [pid scopes]} (resolve/resolve-scope s)]
                          (or (seq scopes) (when pid [pid]) [s]))))
              (distinct))
        scope-vec))

(defn- collect-search-plan
  "Collect and canonicalize the scope and filter inputs before the read budget."
  [{:keys [ns-pattern name-pattern limit scope scopes code-only?] :as params}]
  (let [scope-vec (when (sequential? scopes)
                    (into []
                          (comp (filter string?) (map str/trim)
                                (remove str/blank?) (distinct))
                          scopes))
        multi?    (boolean (seq scope-vec))
        single    (when-not multi? (resolve/resolve-scope scope))
        scope-pids (when multi? (canonical-scope-pids scope-vec))
        lim       (or limit 50)
        [name-pred exact-name-tag] (name-pattern->pred name-pattern)
        has-name-filter? (not (str/blank? name-pattern))
        has-ns-filter?   (and ns-pattern (not (str/blank? ns-pattern)))
        scan-limit (if (or has-name-filter? has-ns-filter? code-only?)
                     client-filter-scan-max
                     (* 30 lim))]
    (assoc params
           :scope-vec scope-vec
           :multi? multi?
           :single single
           :project-id (:pid single)
           :scope-pids scope-pids
           :lim lim
           :name-pred name-pred
           :exact-name-tag exact-name-tag
           :has-name-filter? has-name-filter?
           :has-ns-filter? has-ns-filter?
           :scan-limit scan-limit
           :fetch-limit (if exact-name-tag
                          (max (* 30 lim) 10000)
                          scan-limit))))

(defn- query-tags-for-scope
  "Query the selected scope representation and record the effective fetch limit."
  [{:keys [multi? scope-pids single]} used-limit tags limit]
  (vreset! used-limit limit)
  (cond
    multi? (resolve/query-memory tags nil :limit limit :project-ids scope-pids)
    (seq (:scopes single))
    (resolve/query-memory tags nil :limit limit :project-ids (vec (:scopes single)))
    :else (resolve/query-memory tags nil :limit limit)))

(defn- lang-tag
  "Project the optional language filter to its store tag."
  [lang]
  (cond
    (nil? lang) nil
    (keyword? lang) (str "lang:" (name lang))
    (and (string? lang) (not (str/blank? lang)))
    (str "lang:" (str/trim lang))
    :else nil))

(defn- base-query-tags
  "Project form, visibility, and language filters to store tags, in order."
  [{:keys [form-type visibility lang]}]
  (cond-> ["carto"]
    (and form-type (not (str/blank? form-type)))
    (conj (str "form:" form-type))
    (and visibility (not (str/blank? visibility)))
    (conj (str "vis:" visibility))
    (lang-tag lang) (conj (lang-tag lang))))

(defn- collect-query-plan
  "Collect the tags and stateful query functions for one budgeted read."
  [{:keys [exact-name-tag scan-limit] :as plan}]
  (let [base-tags* (base-query-tags plan)
        used-limit (volatile! (:fetch-limit plan))
        query-tags #(query-tags-for-scope plan used-limit %1 %2)]
    (assoc plan
           :base-tags* base-tags*
           :base-tags (cond-> base-tags* exact-name-tag (conj exact-name-tag))
           :used-limit used-limit
           :query-tags query-tags
           :untagged-fallback #(query-tags base-tags* scan-limit))))

(defn- load-scope-catalog
  "Load the read-model catalog for a single canonical scope bucket. A write
   that names its files dirties only those: the catalog re-reads them by
   their `file:` tag (one tag query per file) and keeps every other row."
  [single]
  (let [pids (vec (:scopes single))]
    (read-model/entries-with
     pids client-filter-scan-max
     #(resolve/query-memory ["carto"] nil
                            :limit client-filter-scan-max :project-ids pids)
     {:source resolve/query-memory
      :file-loader
      (fn [files]
        (reduce (fn [acc f]
                  (let [rows (resolve/query-memory ["carto" (str "file:" f)] nil
                                                   :limit client-filter-scan-max
                                                   :project-ids pids)]
                    (if (read-model/unanswered? nil rows)
                      (reduced nil)
                      (into acc rows))))
                [] files))})))

(defn- use-scope-catalog?
  "Whether a client-side-filtered read can use its single-bucket catalog."
  [{:keys [multi? exact-name-tag fetch-limit single]}]
  (and (not multi?) (nil? exact-name-tag)
       (= fetch-limit client-filter-scan-max) (seq (:scopes single))))

(defn- fetch-search-entries
  "Fetch entries through the catalog or store, preserving the exact-name fallback."
  [{:keys [single ns-pattern name-pattern name-pred base-tags base-tags*
           fetch-limit query-tags multi? exact-name-tag used-limit
           untagged-fallback] :as plan}]
  (let [catalog (when (use-scope-catalog? plan) (load-scope-catalog single))
        fetched (if catalog
                  (read-model/matching
                   (catalog-candidates (vec (:scopes single)) (:entries catalog)
                                       ns-pattern name-pattern name-pred)
                   base-tags)
                  (read-model/first-rows
                   #(query-tags base-tags fetch-limit)
                   (when exact-name-tag
                     (if (and (not multi?) (seq (:scopes single)))
                       #(exact-name-fallback
                         (vec (:scopes single)) name-pattern base-tags*
                         (fn [n] (vreset! used-limit n)))
                       untagged-fallback))))]
    {:catalog catalog
     :fetched fetched
     :truncated? (if catalog
                   (:truncated? catalog)
                   (= (count fetched) @used-limit))}))

(defn- fetch-search-data
  "Boundary: collect entries and mask parent rows owned by a worktree."
  [{:keys [single project-id] :as plan}]
  (let [{:keys [catalog fetched truncated?]} (fetch-search-entries plan)
        entries (if (:parent single)
                  (file-mask/mask-scope-rows project-id fetched)
                  fetched)]
    {:catalog catalog :entries entries :truncated? truncated?}))

(defn- parse-line-tag
  "Parse an indexer's numeric tag, treating an unreadable value as absent."
  [tag]
  (when tag
    (try (Integer/parseInt tag)
         (catch Exception _ nil))))

(defn- entry-location
  "Backfill location only for tagless entries on an explicitly bounded read."
  [entry project-id {:keys [file-tag line-num]}
   {:keys [locations? has-name-filter? has-ns-filter?]}]
  (when (and (or (nil? file-tag) (nil? line-num))
             (or locations? has-name-filter? has-ns-filter?))
    (resolve/snippet->location entry project-id)))

(defn- search-row
  "Project one accepted entry to the pinned search row, including :entry-id for dedup."
  [{:keys [entry tags file-tag line-num end-num qn loc multi?]}]
  (let [file (or file-tag (:file loc))
        line (or line-num (:line loc))
        end  (or end-num (:end-line loc))
        gen? (boolean (some #(= "macro-generated" (str %)) tags))
        by   (resolve/extract-tag "defined-by:" tags)]
    (cond-> {:qn qn
             :file file
             :line line
             :type (resolve/extract-tag "form:" tags)
             :visibility (resolve/extract-tag "vis:" tags)
             :entry-id (str (:id entry))}
      end    (assoc :end-line end)
      gen?   (assoc :macro-generated? true :defined-by by)
      multi? (assoc :scope (:project-id entry)))))

(defn- entry->search-row
  "Filter and project one entry, or return nil when it does not belong."
  [entry {:keys [project-id multi? name-pred code-only?] :as plan} ns-match?]
  (let [tags (:tags entry)
        qn (resolve/extract-tag "qn:" tags)
        nm (resolve/extract-tag "ns:" tags)
        file-tag (resolve/extract-tag "file:" tags)
        line-num (parse-line-tag (resolve/extract-tag "line:" tags))
        end-num (parse-line-tag (resolve/extract-tag "end-line:" tags))]
    (when (and qn (ns-match? nm) (name-pred (entry-name entry))
               (or (not code-only?) (code-entry? tags))
               (not (anchor/unanchored? tags)))
      (let [location-tags {:file-tag file-tag :line-num line-num}
            loc (entry-location entry project-id location-tags plan)]
        (search-row {:entry entry :tags tags :file-tag file-tag
                     :line-num line-num :end-num end-num :qn qn
                     :loc loc :multi? multi?})))))

(defn- project-search-rows
  "Pipeline: apply client filters and project entries to rows in fetch order."
  [entries {:keys [ns-pattern] :as plan}]
  (let [ns-match? (ns-pattern->matcher ns-pattern)]
    (into [] (keep #(entry->search-row % plan ns-match?)) entries)))

(defn- confine-search-rows
  "Pipeline: remove rows belonging to sibling or nested worktrees."
  [raw-rows {:keys [multi? project-id]}]
  (if (and (not multi?) project-id)
    (scope-rows/keep-scope-rows (scope-bounds project-id) raw-rows)
    {:rows raw-rows :dropped 0}))

(defn- select-identity-row
  "Select the canonical member, else a located member; fossils have neither."
  [rows project-id]
  (let [pid (or (:scope (first rows)) project-id)
        want (cid/canonical-id-for (:qn (first rows)) pid)]
    (or (when want (some #(when (= want (:entry-id %)) %) rows))
        (some #(when (:file %) %) rows))))

(defn- dedupe-search-rows
  "Pipeline: deduplicate by (qn, scope), remove internal ids, then cap results."
  [raw-rows {:keys [project-id lim]}]
  (let [grouped (group-by (fn [r] [(:qn r) (:scope r)]) raw-rows)]
    (into []
          (comp (keep #(select-identity-row % project-id))
                (map #(dissoc % :entry-id)) (take lim))
          (vals grouped))))

(defn- search-result-meta
  "Build result metadata without dropping present-with-nil :ns-pattern.
   A read answered from the previous catalog while it is rebuilt carries
   :catalog-stale? and :catalog-age-ms."
  [rows {:keys [ns-pattern multi? scope-vec]} {:keys [out-of-scope truncated? catalog]}]
  (cond-> {:ns-pattern ns-pattern :count (count rows)}
    multi? (assoc :scopes scope-vec)
    (pos? out-of-scope) (assoc :out-of-scope out-of-scope)
    truncated? (assoc :truncated? true)
    (:stale? catalog) (assoc :catalog-stale? true
                             :catalog-age-ms (:age-ms catalog))))

(defn- attach-search-result
  "Boundary: attach completeness and search metadata after the pure pipeline."
  [{:keys [catalog entries truncated?]} {:keys [rows dropped]} plan]
  (let [rows (dedupe-search-rows rows plan)]
    (cerr/attach-result
     rows
     (cerr/store-result (read-model/unanswered? catalog entries) :carto-search
                        (search-result-meta rows plan {:out-of-scope dropped
                                                        :truncated? truncated?
                                                        :catalog catalog})))))

(defn- run-carto-search
  "Run the collected plan through fetch, projection, confinement, and result boundary."
  [plan]
  (let [plan (collect-query-plan plan)
        fetched (fetch-search-data plan)
        raw-rows (project-search-rows (:entries fetched) plan)]
    (attach-search-result fetched (confine-search-rows raw-rows plan) plan)))

(defn carto-search
  "Tag-filtered carto search.

   A single-scope read keeps only rows whose absolute file lies under the
   scope's root (or, for a worktree scope, its parent's root) and outside every
   OTHER linked worktree of that checkout (`scope-rows`). The count it dropped
   is reported as `:out-of-scope` in the result meta.
   Params: {:ns-pattern str :name-pattern str :form-type str :visibility str
            :limit int :scope str :scopes [str] :locations? bool
            :code-only? bool}

   `:code-only?` drops entries that positively declare a non-code `lang:`/
   `form:` tag (see `code-entry?`). Applied BEFORE `:limit`, so the budget is
   spent on code, and it scrolls the full in-scope set like the other
   client-side filters.
   Returns [{:qn :file :line :type :visibility}] — at most `limit` (default 50)
   entries. The row shape is PINNED: keys a row does not need are absent, never
   false, so no consumer sees a widened map (search-macro-generated-test).
   A row whose entry carries the `macro-generated` tag also carries
   `:macro-generated? true` and `:defined-by <macro-qn>` — the defining macro
   for a var no one wrote, such as a defrecord constructor or a defprotocol
   method. Absent on every other row.
   name-pattern: glob (`*` / `.*`), /regex/, or exact string — filters on the
   fn/var name portion of qn. Only the exact form is pushed to the store as a
   `name:` tag; glob/regex forms are matched client-side.

   Scope semantics:
     * `:scopes` (vec) wins — runs a single multi-project query via
       `:project-ids` OR-filter (Qdrant `project-id IN [...]`). De-duped,
       blanks stripped before dispatch.
     * Empty `:scopes` (or nil) degrades to `:scope` (single-project).
     * Both nil = cross-project query (no project-id filter).

   `:file` and `:line` are projected from the `file:<path>` / `line:<n>`
   tags emitted by the indexer at scan time — zero file IO, no budget tax.

   `:end-line` is projected the same way from `end-line:<n>`, and is ABSENT
   rather than nil on a row whose entry does not carry one.

   `:locations?` is legacy. When true, callers that need full
   `resolve/snippet->location` semantics (col + parsed form-text) trigger the
   per-row file IO path. The default tag-projection path covers every
   detector + KG query that previously needed locations? true.

   Result-set dedupe: several rows can share one (qn, scope) when a form was
   indexed under more than one project-id spelling — identity is UUID v5 over
   (qn, project-id), so an absolute-path scope mints a different id than the
   canonical short name and BOTH rows survive.

   The group is resolved by CANONICAL IDENTITY: the row whose entry id is
   `(cid/canonical-id qn project-id)` wins. That is a total tie-break needing
   no ordering and no recency tag. It falls back to prefer-a-row-with-`:file`,
   then first-seen, so a group with no canonical member keeps its previous
   answer rather than vanishing. The id is carried internally and dropped
   before the rows are returned.

   Preferring `:file` alone does NOT discriminate — a non-canonical row
   carries `file:` and `line:` tags too, so that pass degenerated to
   first-seen and different readers disagreed about one form's line."
  [params]
  (let [plan (collect-search-plan params)]
    (resolve/run-budgeted :carto-search #(run-carto-search plan) [])))

;; =============================================================================
;; 6. compute-cut-edges
;;
;; Conformal mapping cut analysis for ns-extraction.
;;
;; Given a set of qualified names representing forms that will move into a
;; new namespace, partition the KG :depends-on edges incident to that set:
;;
;;   :internal  — both endpoints inside the set; stay internal to new ns
;;   :outbound  — from inside the set, to outside;  new ns must :require
;;                the target namespaces
;;   :inbound   — from outside the set, to inside;  caller namespaces need
;;                an updated :require / re-export
;;
;; Edges are modeled internally as `CutEdge` ADT values (closed sum type)
;; so any future variant addition triggers a compile-time exhaustiveness
;; failure in `adt-case` consumers. The public response flattens ADT values
;; to plain `{:from :to}` maps for JSON-friendly serialization.
;; =============================================================================

