(ns hive-carto.cartography.handlers.kg-queries
  "Handlers for carto_definition, carto_callers, carto_callees,
   carto_implements, carto_search, carto_cut_edges, carto_verify_isomorphism."
  (:require [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result coerce-int coerce-string-vec]]
            [hive-carto.carto-editing.errors :as cerr]
            [hive-carto.carto-editing.queries :as cq]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-spi.schema.derive :as der]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.handlers.multi-search :as multi-search]
            [hive-carto.cartography.handlers.scope-expand :as scope-expand]
            [hive-carto.cartography.handlers.scope-hint :as scope-hint]
            [hive-carto.cartography.staleness :as staleness]
            [hive-carto.artisan.carto.read.search :as search]
            [hive-carto.artisan.carto.read.edge-helpers :as edge-helpers]
            [hive-carto.cartography.divergence :as divergence]
            [hive-carto.cartography.path-anchor :as anchor]
            [hive-carto.cartography.handlers.overlay-rows :as overlay]
            [hive-carto.cartography.handlers.answer-rows :as answer-rows]
            [hive-carto.cartography.handlers.answer-compact :as compact]
            [hive-carto.cartography.scope-path :as scope-path]
            [hive-carto.cartography.handlers.edge-index :as edge-index]
            [malli.core :as m]
            [hive-carto.cartography.worktree.file-mask :as file-mask]
            [hive-carto.artisan.carto.read.schema :as schema-read]
            [hive-carto.cartography.param-alias :as param-alias]))

(declare scope-indexed? scope-has-edges?)

(declare attach-result-meta coerce-edge-list summarize-last-result)

(declare carto-qn-op)

(defn- staleness-marker
  "Staleness marker for `scope`, or nil. Probe: the `:staleness-probe` param,
   else `staleness/active-probe` (read at call time). Never throws.

   2-arity: the scope-wide `staleness/marker`.
   3-arity: the per-answer `staleness/answer-marker` — nil unless a changed
   file is one the answer cites. `answer-files` may be a delay; it is forced
   only when the scope has changed files."
  ([{:keys [staleness-probe]} scope]
   (staleness/marker (or staleness-probe (staleness/active-probe)) scope))
  ([{:keys [staleness-probe]} scope answer-files]
   (rescue nil
     (let [report (staleness/-report (or staleness-probe (staleness/active-probe)) scope)]
       (when (pos? (long (or (:files-changed report) 0)))
         (staleness/answer-marker
          report (force answer-files)
          (rescue nil (config/scope->project-dir (config/resolve-scope-or-pwd scope)))))))))

(defn handle-carto-definition
  "Resolve a semantic qn or structural FormAddress to definition data.

   Accepts `:qn` (canonical), `:function` (legacy alias), or `:address`
   with its source `:file`. Semantic qns retain schema/caller enrichment;
   structural addresses resolve directly through hive-shape.

   The divergence probe is pointed at the file the answer RESOLVED to, not
   only at a caller-supplied one, so a semantic qn lookup still reports when
   the row it just returned disagrees with disk."
  [params]
  (let [{:keys [qn function address file mode scope]} params
        qn   (or qn function)
        conflict (param-alias/name-conflict "carto_definition" params)
        chk  (when-not address
               ((:coerce->result @carto-qn-op)
                (select-keys params [:qn :function :scope])))]
    (cond
      conflict
      (error-result conflict)

      (and chk (r/err? chk))
      (error-result
       (str "Invalid carto_definition args: " (pr-str (:explanation chk))))

      (and (nil? address) (str/blank? qn))
      (error-result
       (str "carto_definition takes `qn` (ns/name), or `address` with `file` for a "
            "structural address. Example: `carto definition qn=\"my.ns/my-fn\"`. "
            (if-let [n (:ns params)]
              (str "For the forms of namespace " (pr-str n) " use `carto ns namespace="
                   (pr-str n) "`.")
              "For a bare name, find its qn with `carto search name-pattern=\"my-fn\"`.")))

      :else
      (let [query   {:qn qn
                     :address address
                     :file file
                     :mode mode
                     :scope scope}
            rows    (cq/carto-definition query)
            schemas (when-not address
                      (r/rescue [] (cq/schemas-of {:qn qn :scope scope})))
            meta'   (attach-result-meta rows (assoc params
                                                    :index-probe :forms
                                                    :file (or file
                                                              (:file (first rows)))))
            stale   (staleness-marker params scope (keep :file rows))]
        (text-result
         (merge {:command "carto_definition"
                 :qn      qn
                 :address address
                 :scope   (config/resolve-scope-or-pwd scope)
                 :found?  (boolean (seq rows))
                 :entry   (first rows)}
                (when (seq schemas)
                  {:schemas           (vec schemas)
                   :schema-provenance (schema-read/provenance-summary schemas)})
                (when stale {:staleness stale})
                meta'))))))

(defn- row-namespace
  "The namespace segment of a row's `:qn` (the part before the first
   slash), or nil when the row carries no qn or the qn has no namespace."
  [{:keys [qn]}]
  (when qn
    (let [s (str qn)
          i (str/index-of s "/")]
      (when (and i (pos? i)) (subs s 0 i)))))

(defn- quoted-row?
  "True when `row`'s stored edge is the quoted-symbol tier — a late-bound
   reference, not a call."
  [{:keys [source-type]}]
  (= "quoted-symbol" (some-> source-type name)))

(defn caller-namespaces
  "Sorted distinct namespaces of edge `rows`, read from each row's `:qn`
   (the part before the first slash, since a namespace holds none). A row
   whose qn carries no namespace is skipped."
  [rows]
  (->> rows
       (keep row-namespace)
       distinct
       sort
       vec))

(defn caller-namespace-split
  "Partition `rows`' namespaces into `:namespaces` (at least one
   non-quoted caller row) and `:quoted-namespaces` (every caller row in
   that namespace is :quoted-symbol — a late-bound reference, never a
   call). A namespace with both kinds of row counts only under
   `:namespaces`, since it does have a real caller there. Pure."
  [rows]
  (let [by-ns      (group-by row-namespace (remove (comp nil? row-namespace) rows))
        real-ns    (into #{}
                         (keep (fn [[ns rs]] (when (some (complement quoted-row?) rs) ns)))
                         by-ns)
        quoted-ns  (into #{}
                         (keep (fn [[ns rs]] (when (not (contains? real-ns ns)) ns)))
                         by-ns)]
    {:namespaces        (vec (sort real-ns))
     :quoted-namespaces (vec (sort quoted-ns))}))

(defn common-root
  "The longest directory prefix every one of `paths` shares, ending in a
   slash, or nil when they share none (or there are none). Pure."
  [paths]
  (when-let [dirs (seq (map #(vec (butlast (str/split (str %) #"/"))) paths))]
    (let [shared (reduce (fn [acc d]
                           (into [] (map first) (take-while (fn [[a b]] (= a b))
                                                            (map vector acc d))))
                         dirs)]
      (when (and (seq shared) (not= [""] shared))
        (str (str/join "/" shared) "/")))))

(defn rows-in-scope
  "`rows` restricted to the tree `scope` names. When `scope` is an absolute
   directory, a row whose absolute `:file` lies outside it (bounded by a
   directory, so `/a/feature` does not admit `/a/feature-2`) is dropped; rows
   with no file, or a relative one, are kept. Any other scope (a project id,
   nil) returns `rows` unchanged. Metadata on `rows` is preserved. Pure."
  [rows scope]
  (if-let [dir (when (and (string? scope) (str/starts-with? scope "/"))
                 (if (str/ends-with? scope "/") scope (str scope "/")))]
    (with-meta (filterv (fn [{:keys [file]}]
                          (let [f (some-> file str)]
                            (or (nil? f)
                                (not (str/starts-with? f "/"))
                                (str/starts-with? f dir))))
                        rows)
      (meta rows))
    rows))

(defn scoped-rows
  "Edge `rows` as the tree `scope` names sees them: unchanged parent rows of
   a worktree scope rebased into the worktree, rows still located in a parent
   file the worktree owns dropped (`file-mask/mask-scope-edge-rows`), then
   `rows-in-scope`."
  [rows scope]
  (rows-in-scope (file-mask/mask-scope-edge-rows
                  scope (overlay/rebase-into-worktree rows scope))
                 scope))

(defn compact-rows
  "Edge rows as a reader needs them: `{:root dir :rows [{:qn :file :line} ...]}`
   sorted by qn, `:file` relative to `:root`. `:root` is `anchor` (a project
   directory) when every file lies under it, else the directory all rows
   share, absent when they share none. A row keeps `:source-type` only when it is
   not a plain analysed call, and `:confidence` only below 0.9, since those
   are what tell a `requiring-resolve` or macro-expanded edge from a call
   site. A row whose edge is `:quoted-symbol` carries `:kind \"quoted-symbol\"`
   in place of `:source-type` — it is a late-bound reference the caller only
   quoted, never actually called. Ids, columns and a definition-file equal
   to the file are dropped for indexed rows; missing-entry rows keep their
   target :id and :missing-entry? marker. Pure."
  ([rows] (compact-rows rows nil))
  ([rows anchor]
   (let [files  (keep :file rows)
         anchor (when (and (string? anchor) (str/starts-with? anchor "/"))
                  (if (str/ends-with? anchor "/") anchor (str anchor "/")))
         root   (if (and anchor (seq files)
                         (every? #(str/starts-with? (str %) anchor) files))
                  anchor
                  (common-root files))
         rel    (fn [f] (if (and root f (str/starts-with? (str f) root))
                          (subs (str f) (count root))
                          f))]
     (cond-> {:rows (->> rows
                         (sort-by (comp str :qn))
                         (mapv (fn [{:keys [qn file line source-type confidence id missing-entry?] :as row}]
                                 (cond-> {:qn qn}
                                   file (assoc :file (rel file))
                                   line (assoc :line line)
                                   missing-entry? (assoc :id id :missing-entry? true)
                                   (and source-type (not= "automated" (name source-type)) (not (quoted-row? row)))
                                   (assoc :source-type source-type)
                                   (and (number? confidence) (< confidence 0.9))
                                   (assoc :confidence confidence)
                                   (quoted-row? row)
                                   (assoc :kind "quoted-symbol")))))}
       root (assoc :root root)))))

(def usable-rows
  "Re-export of `answer-rows/usable-rows`: the rows an agent can act on plus
   counts of the require sites, UUID-only missing entries and duplicates left
   out. Pure."
  #'answer-rows/usable-rows)

(def rows-under-scope-roots
  "Re-export of `answer-rows/rows-under-scope-roots`: search rows kept only
   when their absolute file lies under their scope's root, plus the count of
   the rest under `:out-of-scope`. Pure."
  #'answer-rows/rows-under-scope-roots)

(def search-answer
  "Re-export of `handlers.multi-search/search-answer`: the row part of a
   carto search or multi-search answer, held to the requested scope roots,
   with `:dropped` and `:checked`."
  #'multi-search/search-answer)

(defn shaped-rows
  "The row part of a neighbor response under key `k`: the stored rows when
   `:verbose` is true (or \"true\"), else their compact form with its `:root`,
   anchored at the `:scope` directory when one is given. The compact form
   holds only `usable-rows`, and states what it left out under `:dropped`
   when anything was. Pure."
  [k rows {:keys [verbose scope]}]
  (if (contains? #{true "true"} verbose)
    {k (vec rows)}
    (let [{usable :rows dropped :dropped} (usable-rows rows)
          {:keys [root] compact :rows}    (compact-rows usable scope)]
      (cond-> {k compact}
        root          (assoc :root root)
        (seq dropped) (assoc :dropped dropped)))))

(def answer-checks
  "Re-export of `answer-rows/answer-checks`: per-source-root row counts, what
   was excluded and the basis of a compact callers/callees answer. Pure."
  #'answer-rows/answer-checks)

(defn checked-rows
  "`shaped-rows` plus `:summary`, one coverage line
   (`answer-rows/answer-summary`, given the `:edge-index` verdict), and
   `:counts`, the call-site tally (`answer-rows/site-counts`) split by the top
   directory of each row's file under `:answer-root` (the scope's project
   directory; the compact `:root` when none is known), on the compact form,
   which then drops `:dropped` (the summary names the excluded rows; repeats
   are just folded). `:paths-dropped` (rows a paths filter left out) and
   `:paths-display` are threaded into the summary. `:verbose` answers carry
   none of these. Pure."
  [k rows {:keys [verbose edge-index paths-dropped paths-display answer-root] :as params}]
  (let [shaped (shaped-rows k rows params)]
    (if (contains? #{true "true"} verbose)
      shaped
      (let [compact (get shaped k)
            croot   (:root shaped)
            base    (or answer-root croot)
            abs     (fn [f] (if (and croot (string? f) (not (str/starts-with? f "/"))) (str croot f) f))
            top-of  #(answer-rows/top-dir base (abs (:file %)))
            by-top  (mapv #(assoc % :file (str (or (top-of %) "other") "/")) compact)]
        (-> shaped
            (dissoc :dropped)
            (assoc :counts (answer-rows/site-counts top-of compact)
                   :summary (answer-rows/answer-summary
                             {:rows    by-top
                              :dropped (merge (:dropped shaped) paths-dropped)
                              :fn-noun (if (= :callers k) "caller fns" "callee fns")
                              :paths   paths-display}
                             "call sites"
                             edge-index)))))))

(defn answer-root
  "Absolute directory an edge answer for `scope` is read relative to: the
   scope itself when it is an absolute path, else the directory its project
   resolves to when that exists on disk, else nil. Filesystem read."
  [scope]
  (if (and (string? scope) (str/starts-with? scope "/"))
    scope
    (rescue nil
      (let [d (config/scope->project-dir (config/resolve-scope-or-pwd scope))]
        (when (and (string? d) (.isDirectory (java.io.File. ^String d)))
          (scope-path/real-path d))))))

(defn paths-filter
  "Apply a `:paths` filter to edge `rows`. `paths` are resolved against
   `root` (`answer-rows/resolve-paths`); `row-file` picks the file a row is
   judged by (rows themselves are returned unchanged). Answers
   `{:rows kept :paths-dropped {...} :paths-display [...]}`, `{:rows rows}`
   unchanged when no paths were given, or `{:error msg}` when paths were given
   but none could be resolved (a relative path with no known scope root). Pure."
  [paths root row-file rows]
  (let [given (cond (string? paths) [paths] (sequential? paths) (vec paths) :else [])
        given (into [] (comp (filter string?) (remove str/blank?)) given)]
    (if (empty? given)
      {:rows rows}
      (let [abs (answer-rows/resolve-paths root given)]
        (if (empty? abs)
          {:error (str "paths " (pr-str given) " are relative but the scope has no known root"
                       " directory; pass an absolute-path :scope or absolute :paths.")}
          (let [{kept :rows dropped :dropped}
                (answer-rows/rows-under-paths abs (map (fn [r] {:file (row-file r) ::row r}) rows))
                trim (str/replace (str root) #"/+$" "")]
            {:rows          (with-meta (mapv ::row kept) (meta rows))
             :paths-dropped dropped
             :paths-display (mapv (fn [p]
                                    (cond
                                      (not (and (string? root) (scope-path/path-under? p root))) p
                                      (= p trim) "."
                                      :else (subs p (inc (count trim)))))
                                  abs)}))))))

(defn zero-answer-verdict
  "The index verdict for an edge answer. nil when `rows` is non-empty.
   Otherwise refines the edge-layer verdict `edge-v` (nil = the probe could
   not run): a blind scope whose `forms?` probe (0-arg, true/false/nil)
   answers false holds no indexed forms at all (`:reason :no-indexed-forms`);
   an undetermined probe is `{:reason :undetermined}`; an indexed scope whose
   target qn has no entry (`no-entry?`) is `:reason :target-not-indexed`. No
   variant except a plain `{:indexed? true}` lets the summary claim coverage.
   Pure apart from calling `forms?`."
  [rows edge-v no-entry? forms?]
  (cond
    (seq rows) nil

    (false? (:indexed? edge-v))
    (if (and (nil? (:reason edge-v)) (false? (forms?)))
      (assoc edge-v :reason :no-indexed-forms)
      edge-v)

    (nil? edge-v) {:reason :undetermined}

    no-entry? (assoc edge-v :reason :target-not-indexed)

    :else edge-v))

(defn- no-entry?
  "True when an edge query's attached Result says the qn has no carto entry."
  [rows]
  (let [res (cerr/result-of rows)]
    (boolean (and res (r/err? res) (= :carto/no-carto (:error res))))))

(defn edge-answer
  "The shared body of carto_callers / carto_callees for one canonical scope:
   query, scope-filter, paths-filter, verdict and shaping. `k` is :callers or
   :callees, `query-fn` ({:qn :scope} -> rows). A callee row is judged by its
   definition file under `:paths`. Answers {:error msg} or
   {:rows kept :raw scoped :root dir :params params :checked map}."
  [k query-fn {:keys [qn scope paths] :as params}]
  (let [raw   (scoped-rows (query-fn {:qn qn :scope scope}) scope)
        root  (answer-root scope)
        pf    (paths-filter paths root
                            (if (= :callees k) #(or (:definition-file %) (:file %)) :file)
                            raw)]
    (if (:error pf)
      {:error (:error pf)}
      (let [rows    (:rows pf)
            verdict (zero-answer-verdict rows
                                         (when (empty? raw) (edge-index/edge-index scope raw))
                                         (no-entry? raw)
                                         #(scope-indexed? {:scope scope}))
            params  (cond-> (assoc (edge-index/with-edge-index params verdict)
                                   :answer-root   root
                                   :paths-dropped (:paths-dropped pf)
                                   :paths-display (:paths-display pf))
                      (#{:no-indexed-forms :target-not-indexed :undetermined} (:reason verdict))
                      (assoc :index-reason (:reason verdict)))]
        {:rows    rows
         :raw     raw
         :root    root
         :params  params
         :checked (checked-rows k rows params)}))))

(m/=> answer-root [:=> [:cat :any] [:maybe :string]])
(m/=> paths-filter [:=> [:cat :any :any ifn? [:sequential :map]]
                    [:or [:map [:error :string]]
                     [:map [:rows [:sequential :map]]]]])
(m/=> zero-answer-verdict [:=> [:cat [:maybe [:sequential :any]] [:maybe :map] :boolean ifn?]
                           [:maybe :map]])
(m/=> edge-answer [:=> [:cat [:enum :callers :callees] ifn? :map]
                   [:or [:map [:error :string]]
                    [:map [:rows [:sequential :map]] [:checked :map] [:params :map]]]])

(defn handle-carto-callers
  "Return incoming :depends-on edges, plus `:namespaces`, the sorted distinct
   namespaces those callers live in, filed under the top directory of their
   files (`{\"src\" [...] \"test\" [...]}`).

   ONE ROW PER CALL SITE (one call form). `:count` is the number of call
   sites; `:counts` is `{:call-sites n :caller-fns m :by-root {\"src\"
   {:call-sites :caller-fns} ...}}`, where `:caller-fns` counts distinct
   enclosing definitions, so an agent asked about src/ reads `:by-root`
   directly. `:paths [\"src\"]` restricts the answer to rows whose file lies
   under those paths, resolved relative to the scope root (absolute paths are
   kept as given); the summary then says so and counts what it left out.

   `:namespaces` counts only namespaces with at least one NON-quoted caller
   row - a namespace that only holds the target's symbol inside `(quote
   ...)` (e.g. `(requiring-resolve 'ns/f)`) is not a caller. Such
   namespaces instead appear under `:quoted-namespaces` (omitted when
   empty), so an agent trusting `:namespaces` never repeats a late-bound
   reference as a real caller.

   Rows are COMPACT by default (see `compact-rows`): `:qn :file :line`, with
   `:file` relative to the `:root` the response states once. `:verbose true`
   returns the stored rows unchanged.

   Accepts `:qn` (canonical) or `:function` (legacy alias). Args validated
   against :carto/qn-args (hive-spi registry). Carries :scope-source, and an
   empty caller set answered from a cwd-guessed scope carries a :hint - a 0
   from the wrong index is not 'nothing calls this'. An absolute-path scope
   is respelled canonically (symlinks resolved) before it filters rows.

   BLIND vs ABSENT: a zero-caller result carries `zero-answer-verdict` under
   `:index`: blind when the scope holds no relation edge (and `:reason
   :no-indexed-forms` when it holds no forms either) or lies outside its
   project's index root, `:target-not-indexed` when the qn has no entry, and
   `:undetermined` when the index could not be probed. Only a plain indexed
   verdict keeps the coverage claim in `:summary`."
  [params]
  (let [chk ((:coerce->result @carto-qn-op) (select-keys params [:qn :function :scope :paths]))]
    (if (r/err? chk)
      (error-result (str "Invalid carto_callers args: " (pr-str (:explanation chk))))
      (let [{:keys [qn function scope]} params
            qn (or qn function) scope (scope-path/canonical-scope scope)]
        (if (str/blank? qn)
          (error-result "Provide 'qn' — qualified name like ns/form-name")
          (let [ans (edge-answer :callers #(cq/carto-callers %) (assoc params :qn qn :scope scope))]
            (if-let [e (:error ans)]
              (error-result e)
              (let [{:keys [rows checked params]} ans
                    meta'    (attach-result-meta rows params)
                    stale    (staleness-marker params scope (answer-rows/answer-files rows (fn [] (rescue nil (keep :file (cq/carto-definition {:qn qn, :scope scope}))))))
                    {:keys [namespaces quoted-namespaces]} (caller-namespace-split rows)
                    verbose? (contains? #{true "true"} (:verbose params))
                    root     (config/resolve-scope-or-pwd scope)]
                (text-result (merge {:command    "carto_callers"
                                     :qn         qn
                                     :scope      root
                                     :count      (if verbose? (count rows) (get-in checked [:counts :call-sites]))
                                     :namespaces (if verbose?
                                                   namespaces
                                                   (answer-rows/namespaces-by-root
                                                    (or (:answer-root params) root) row-namespace rows namespaces))}
                                    (when (seq quoted-namespaces)
                                      {:quoted-namespaces quoted-namespaces})
                                    checked
                                    (when stale {:staleness stale})
                                    meta'))))))))))

(defn handle-carto-callees
  "Return outgoing :depends-on edges, ONE ROW PER CALL SITE. Rows are COMPACT
   by default (see `compact-rows`); `:verbose true` returns the stored rows
   unchanged. `:count` is the call-site count and `:counts` the
   `{:call-sites :caller-fns :by-root}` tally (here `:caller-fns` counts
   distinct callee definitions). `:paths` keeps only callees whose definition
   file lies under those paths, resolved relative to the scope root.

   Accepts `:qn` (canonical) or `:function` (legacy alias). Args validated
   against :carto/qn-args (hive-spi registry). Carries :scope-source, and an
   empty callee set answered from a cwd-guessed scope carries a :hint.
   A zero result also carries the `zero-answer-verdict` under `:index` - see
   handle-carto-callers.
   `:staleness` appears only when a changed file is one the answer cites."
  [params]
  (let [chk ((:coerce->result @carto-qn-op) (select-keys params [:qn :function :scope :paths]))]
    (if (r/err? chk)
      (error-result (str "Invalid carto_callees args: " (pr-str (:explanation chk))))
      (let [{:keys [qn function scope]} params
            qn (or qn function) scope (scope-path/canonical-scope scope)]
        (if (str/blank? qn)
          (error-result "Provide 'qn' — qualified name like ns/form-name")
          (let [ans (edge-answer :callees #(cq/carto-callees %) (assoc params :qn qn :scope scope))]
            (if-let [e (:error ans)]
              (error-result e)
              (let [{:keys [rows checked params]} ans
                    verbose? (contains? #{true "true"} (:verbose params))
                    meta'    (attach-result-meta rows params)
                    stale    (staleness-marker params scope (answer-rows/answer-files rows (fn [] (rescue nil (keep :file (cq/carto-definition {:qn qn, :scope scope}))))))]
                (text-result (merge {:command "carto_callees"
                                     :qn      qn
                                     :scope   (config/resolve-scope-or-pwd scope)
                                     :count   (if verbose? (count rows) (get-in checked [:counts :call-sites]))}
                                    checked
                                    (when stale {:staleness stale})
                                    meta'))))))))))

(defn- implements-edge-response
  "Shared body of handle-carto-implements / handle-carto-implementers: validate
   against :carto/qn-args, require a non-blank qn, run `query-fn` ({:qn :scope}
   -> rows) and answer `{:command :qn :scope :count rows-key rows}` plus
   attach-result-meta (:scope-source, a cwd-guess :hint, and on a zero result
   the `edge-index/edge-index` verdict under `:index`)."
  [command rows-key query-fn params]
  (let [chk ((:coerce->result @carto-qn-op) (select-keys params [:qn :function :scope]))]
    (if (r/err? chk)
      (error-result (str "Invalid " command " args: " (pr-str (:explanation chk))))
      (let [{:keys [qn function scope]} params
            qn (or qn function) scope (scope-path/canonical-scope scope)]
        (if (str/blank? qn)
          (error-result "Provide 'qn' — qualified name like ns/form-name")
          (let [rows   (scoped-rows (query-fn {:qn qn :scope scope}) scope)
                meta'  (attach-result-meta
                        rows (edge-index/with-edge-index params (edge-index/edge-index scope rows)))]
            (text-result (merge {:command command
                                 :qn      qn
                                 :scope   (config/resolve-scope-or-pwd scope)
                                 :count   (count rows)
                                 rows-key (vec rows)}
                                meta'))))))))

(defn handle-carto-implements
  "Return outgoing :implements edges [{:protocol-qn :file :line}].

   Accepts `:qn` (canonical) or `:function` (legacy alias). Args validated
   against :carto/qn-args (hive-spi registry). Carries :scope-source, and an
   empty result answered from a cwd-guessed scope carries a :hint.
   A zero result also probes the EDGE layer and reports it as
   `:index {:indexed? bool :probe :edges}` — see handle-carto-callers."
  [params]
  (implements-edge-response "carto_implements" :implements
                            #(cq/carto-implements %) params))

(defn handle-carto-implementers
  "Return INCOMING :implements edges — who implements protocol `qn` — as
   `:implementers [{:qn :impl-qn :file :line}]`. The reverse of
   carto_implements, which answers what a form implements and so returns 0 on
   a protocol.

   Accepts `:qn` (canonical) or `:function` (legacy alias), validated against
   :carto/qn-args. Same :scope-source / :hint / zero-result
   `:index {:indexed? bool :probe :edges}` probe as carto_implements.
   Scope-bucketed: implementers indexed under another scope are not seen.

   `query-fn` ({:qn :scope} -> rows) is an injectable seam (DIP), defaulting
   to the live `cq/carto-implementers`."
  ([params]
   (handle-carto-implementers params #(cq/carto-implementers %)))
  ([params query-fn]
   (implements-edge-response "carto_implementers" :implementers query-fn params)))

(def ^:private carto-search-op
  (delay (op-schemas/install!)
         (der/compile-op :carto/search-args)))

(def ^:private carto-qn-op
  (delay (op-schemas/install!)
         (der/compile-op :carto/qn-args)))

(defn handle-carto-search
  "Tag-filtered carto search; a non-blank `:query` routes to multi-search.
   Params: ns-pattern, name-pattern, form-type, visibility, limit, scope, scopes,
   directory, code-only?, query (semantic — delegated).

   `:code-only?` drops entries that positively declare a non-code lang:/form:
   tag (deps.edn keys, vendored .clj-kondo configs). Accepts true or \"true\".
   Args are boundary-validated against :carto/search-args (hive-spi registry);
   malformed args short-circuit to an error-result.

   PATTERN SEMANTICS (the tool's least discoverable surface — both defaults are
   whole-token, NOT substring):
     :name-pattern  bare  -> EXACT whole-name equality (`rerank` matches only a
                             form NAMED rerank)
                    /re/  -> regex `re-find` (the substring escape hatch)
                    *glob -> glob; `.*` and `*` are match-all
     :ns-pattern    bare  -> PREFIX (`hive-mcp.memory` hits, plain `memory` does not)
                    *glob -> glob, so `*memory*` is the contains form
   Example: {:ns-pattern \"hive-carto.cartography\" :name-pattern \"/scope/\"}.
   A zero-hit result names the mode each pattern was read in via :hint, and the
   modes are always echoed as :name-mode / :ns-mode.

   `:query` delegation contract (kanban 20260715200943): carto_search has NO
   semantic rank of its own — a free-text `:query` used to be silently dropped,
   degrading to an arbitrary tag-scan prefix. Any non-blank `:query` now
   delegates the WHOLE call to `handle-multi-search` (semantic + tag modes,
   loud per-scope error reporting). Response envelope is carto_multi_search's.

   Scope semantics:
     * `:scopes` (vec, plural) — multi-project OR-search. De-duped, blank-stripped
       client-side; pushed down as Qdrant `project-id IN [...]`. Echoed back in
       `:scopes` of the response.
     * `:scope` (single) — legacy single-project path. Echoed in `:scope`.
     * `:scopes` non-empty wins over `:scope` when both supplied.

   `:directory` (FX1-B2): the dispatcher resolves an explicit `:directory` to its
   project ROOT and hands that on as `:scope`, so by the time this handler runs
   the scope no longer says the caller meant a nested directory. A `:directory`
   nested below its project root therefore narrows single-scope hits to those
   whose `:file` lives under it, exactly as a nested-path `:scope` does; it wins
   over a `:scope` that is only the project root. Ignored under `:scopes`.

   BLIND vs ABSENT: a zero-hit result probes
   whether the scope holds ANY indexed form and reports it as
   `:index {:indexed? bool}`. When it holds none, the `:hint` says carto cannot
   SEE the scope and names the remedy, instead of advising on pattern modes —
   which would send the caller to retry, get another 0, and conclude the code
   does not exist. The probe runs only on a zero hit.

   Every response also carries `:scope-source` (:explicit | :derived-from-cwd);
   a zero-row result answered from a cwd-guessed scope carries a `:hint` naming
   that guess, so the 0 is never read as 'this code does not exist'.

   Sets `:locations? true` explicitly — MCP callers are humans/agents that
   want :file/:line surfaced. The underlying `cq/carto-search` defaults to
   false for hot-path enumerators."
  [params]
  (if (seq (multi-search/request-queries params))
    (multi-search/handle-multi-search params)
    (let [chk ((:coerce->result @carto-search-op)
               (select-keys params [:ns-pattern :name-pattern :form-type
                                    :visibility :limit :scope :scopes :lang
                                    :code-only?]))]
      (if (r/err? chk)
        (error-result (str "Invalid carto_search args: " (pr-str (:explanation chk))))
        (let [{:keys [ns-pattern name-pattern form-type visibility limit scope scopes
                      scope-source lang code-only? directory]} params
              scope-vec (scope-expand/expand-read-scopes
                         ;; a workspace in :scopes stands for its members
                         (into [] (distinct) (coerce-string-vec scopes)))
              multi?    (boolean (seq scope-vec))
              lim       (or (coerce-int limit) 50)
              code?     (contains? #{true "true"} code-only?)
              ;; The directory itself when the caller named one, else the scope:
              ;; the dispatcher already collapsed :directory into a root :scope.
              narrow-to (when-not multi?
                          (config/subdir-scope-path
                           (if (and (string? directory) (not (str/blank? directory)))
                             directory
                             scope)))
              ;; The subdir post-filter runs AFTER :limit, so a narrowed search
              ;; over-fetches or in-subdir hits fall outside the window.
              fetch-lim (if narrow-to (* 20 lim) lim)
              raw-rows  (cq/carto-search {:ns-pattern   ns-pattern
                                          :name-pattern name-pattern
                                          :form-type    form-type
                                          :visibility   visibility
                                          :lang         lang
                                          :code-only?   code?
                                          :limit        fetch-lim
                                          :scope        (when-not multi? scope)
                                          :scopes       (when multi? scope-vec)
                                          :locations?   true})
              ;; A carto index is bucketed per canonical project-id, so a scope
              ;; or directory that names a nested subdir answers from the whole
              ;; project bucket. Narrow single-scope hits to those whose :file
              ;; lives under the subdir (Card 20260705234837).
              rows      (if narrow-to
                          (into [] (take lim)
                                (config/filter-hits-to-subdir narrow-to raw-rows))
                          (vec raw-rows))
              meta'     (attach-result-meta rows)
              health    (when-not multi? (staleness/index-health scope))
              scope*    (when-not multi? (config/resolve-scope-or-pwd scope))
              ;; Freshness signal: compare stored per-file hashes vs disk, no
              ;; rescan. Fresh scope carries :stale? false (Card 20260731144636).
              stale     (when-not multi? (staleness-marker params scope (keep :file rows)))
              name-mode (search/name-pattern-mode name-pattern)
              ns-mode   (search/ns-pattern-mode ns-pattern)
              ;; Only on a zero hit: was the search BLIND or was the form ABSENT.
              indexed?  (when (empty? rows)
                          (scope-indexed? {:scope  (when-not multi? scope)
                                           :scopes (when multi? scope-vec)}))
              ;; The scope clause and the pattern-mode clause answer different
              ;; questions about the same 0; a caller needs whichever applies.
              scope-rep (scope-hint/scope-report
                         (cond-> {:hit-count    (count rows)
                                  :scope        scope*
                                  :scope-source (if multi? :explicit scope-source)}
                           (some? indexed?) (assoc :indexed? indexed?)
                           (:degraded health) (assoc :degraded (:degraded health)
                                                     :degraded? true)
                           (seq (:warnings health)) (assoc :warnings (:warnings health))
                           (:log-path health) (assoc :log-path (:log-path health))))
              ;; A blind scope makes pattern-mode advice actively misleading.
              mode-hint (when-not (false? indexed?)
                          (scope-hint/tag-search-hint
                           {:hit-count    (count rows)
                            :name-pattern name-pattern :name-mode name-mode
                            :ns-pattern   ns-pattern   :ns-mode   ns-mode}))
              dir-hint  (when (and narrow-to (empty? rows))
                          (str "No indexed forms under " narrow-to
                               ". If it is a linked worktree or a new directory, index it with"
                               " `carto auto --directory " narrow-to "`; until then this"
                               " search cannot see it."))
              hint      (some->> [(:hint scope-rep) mode-hint dir-hint]
                                 (remove nil?) seq (str/join " "))
              base      (cond-> {:command    "carto_search"
                                 :ns-pattern ns-pattern
                                 :ns-mode    ns-mode
                                 :name-mode  name-mode
                                 :form-type  form-type
                                 :visibility visibility
                                 :limit      lim
                                 :count      (count rows)
                                 :results    (vec rows)}
                          ;; compact + locatable: :file relative to the scope
                          ;; root stated once under :roots (verbose keeps rows)
                          true         (merge (multi-search/search-answer
                                               {:anchor   anchor/*anchor*
                                                :scopes   (if multi? scope-vec [(or narrow-to scope*)])
                                                :rows     rows
                                                :verbose? (contains? #{true "true"} (:verbose params))
                                                :copy-filter (answer-rows/copy-filter params)}))
                          lang         (assoc :lang lang)
                          multi?       (assoc :scopes scope-vec)
                          (not multi?) (assoc :scope scope*)
                          narrow-to    (assoc :narrowed-to narrow-to))]
          (text-result
           (let [out (cond-> (merge base meta'
                                    (dissoc scope-rep :hint))
                       hint  (assoc :hint hint)
                       stale (assoc :staleness stale))]
             (if (contains? #{true "true"} (:verbose params))
               out
               (into {}
                     (remove (comp nil? val))
                     (-> out
                         (dissoc :limit)
                         (update :results #(compact/select-row-keys
                                            (:select params)
                                            (compact/compact-search-rows %)))))))))))))

(defn scope-indexed?
  "True when `scope` (or any of `scopes`) has at least ONE indexed form.

   Answers the question a zero-hit result cannot: was the search BLIND or was
   the form ABSENT. Run only on a zero-hit query — it costs one extra
   pattern-less probe — and answers nil when the probe itself throws, so an
   unavailable store reports nothing rather than claiming the scope is empty."
  [{:keys [scope scopes]}]
  (rescue nil
    (boolean (seq (cq/carto-search (cond-> {:limit 1 :locations? false}
                                     (seq scopes) (assoc :scopes scopes)
                                     (not (seq scopes)) (assoc :scope scope)))))))

(defn scope-has-edges?
  "True when `scope` has at least ONE indexed call edge, false when it has
   none, nil when the probe could not run.

   Answers the question a zero-caller result cannot: is the scope's EDGE
   LAYER empty, or does the form genuinely have no callers. Run only on a
   zero-hit query.

   Delegates to the edge layer that owns slot queries, so the scope is
   canonicalized to its alias-set bucket the same way the caller/callee
   lookups themselves canonicalize it — a probe matching one spelling of a
   scope the edges were stored under another would report 'no edges' for a
   fully indexed project."
  [scope]
  (edge-helpers/scope-has-edges? scope))

(defn handle-carto-cut-edges
  "Compute partition of KG :depends-on edges incident to an extraction set.

   Params:
     qns   — vector of qualified names ('ns/fn-name') [required, non-empty]
     scope — project scope (default: hive-mcp)

   Returns the public ROP from `cq/compute-cut-edges` lifted into the MCP
   text response: on success, the :ok payload merges into the response;
   on error, :error / :details surface the failing qn or budget-exhaustion."
  [{:keys [qns scope]}]
  (let [qn-vec (coerce-string-vec qns)]
    (cond
      (empty? qn-vec)
      (error-result (str "Provide 'qns' — non-empty vector of qualified names "
                         "(e.g. [\"my.ns/foo\" \"my.ns/bar\"])"))

      :else
      (let [result (cq/compute-cut-edges {:qns qn-vec :scope scope})
            ok?    (contains? result :ok)
            base   {:command "carto_cut_edges"
                    :scope   (config/resolve-scope-or-pwd scope)
                    :qns     qn-vec
                    :ok?     ok?}]
        (text-result
         (cond
           ok?  (merge base
                       (:ok result)
                       ;; Sets do not survive JSON; expose as sorted vec.
                       {:requires-needed   (vec (sort (:requires-needed   (:ok result))))
                        :callers-to-update (vec (sort (:callers-to-update (:ok result))))})
           :else (merge base
                        {:error   (:error result)
                         :details (dissoc result :error)})))))))

(defn handle-carto-verify-isomorphism
  "Post-refactor call-graph integrity check. Triggers an incremental rescan
   of `changed-files`, rebuilds the KG edge set for every qn participating
   in `pre-graph`, and classifies faults (broken-edge / missing-require /
   orphaned-re-export / new-edge).

   Params:
     pre-graph     — vec of edges [{:from qn :to qn}] captured before
                     the refactor (required, non-empty). Accepts {:caller
                     :callee} synonym or [[from to] ...] tuple form.
     changed-files — vec of file paths mutated by the refactor. Optional;
                     when empty the rescan is skipped.
     scope         — project-id (default: hive-mcp)
     skip-rescan?  — bool; when true the KG is NOT re-indexed before the
                     diff (useful when the caller already rescanned, or in
                     tests that stub the KG).

   PROVENANCE: every response names the index the verdict was read from —
   `:scope` plus `:staleness`, the best-effort staleness marker for that scope.
   An UNKNOWN marker is rendered `{:known? false :reason :probe-unavailable}`,
   never omitted and never spelled like a fresh index: a verdict computed
   against an index whose freshness could not be established is not the same
   claim as one computed against a scope proven in sync with disk.
   `:rescan` (threaded up from verify-isomorphism) states whether THIS run
   refreshed the index for `changed-files`.

   Returns (hive-dsl ROP lifted into MCP text response):
     (r/ok  {:isomorphic? true  :forms-verified N :edges-checked M})
     (r/err :iso/not-isomorphic
            {:isomorphic? false :broken-edges [...] :missing-requires [...]
             :orphaned-re-exports [...] :new-edges [...]})
     (r/err :iso/index-not-refreshed  {:isomorphic? :unverified :rescan {...}})
       — the rescan was requested and did not run, so nothing was compared."
  [{:keys [pre-graph changed-files scope skip-rescan?] :as params}]
  (let [edges         (coerce-edge-list pre-graph)
        changed-files (cond
                        (nil? changed-files)        []
                        (string? changed-files)     (if (str/blank? changed-files)
                                                      []
                                                      [(str/trim changed-files)])
                        (sequential? changed-files) (into []
                                                          (comp (filter string?)
                                                                (map str/trim)
                                                                (remove str/blank?))
                                                          changed-files)
                        :else                       [])]
    (cond
      (empty? edges)
      (error-result (str "Provide 'pre-graph' — non-empty vector of edges "
                         "(e.g. [{:from \"my.ns/foo\" :to \"other.ns/bar\"}])"))

      :else
      (let [result (cq/verify-isomorphism {:pre-graph     edges
                                           :changed-files changed-files
                                           :scope         scope
                                           :skip-rescan?  (boolean skip-rescan?)})
            ok?    (r/ok? result)
            stale  (staleness-marker params scope)
            base   {:command       "carto_verify_isomorphism"
                    :scope         (config/resolve-scope-or-pwd scope)
                    :staleness     (or stale {:known? false
                                              :reason :probe-unavailable})
                    :changed-files changed-files
                    :ok?           ok?}]
        (text-result
         (cond
           ok?   (merge base (:ok result))
           ;; r/err shape: {:error category ...stats}. Surface category +
           ;; merge the stats fields (broken-edges, missing-requires, …)
           ;; into the response payload.
           :else (merge base
                        {:error (:error result)}
                        (dissoc result :error))))))))

(defn attach-result-meta
  "Lift the ::cerr/result attached as metadata on a carto query's return
   coll into the flat response map, so MCP consumers without access to
   Clojure metadata still see the Result envelope.

   The 2-arity also attributes the scope the query was answered from
   (:scope-source, plus :hint when an empty `coll` came back from a scope
   inferred from the server cwd, or from a scope the caller probed and found
   unindexed) — an empty result from the wrong or unbuilt index is otherwise
   indistinguishable from 'this form has none'. Callers that probed pass
   :indexed? together with :index-probe naming WHICH index they probed, and
   :index-reason / :index-root when the verdict has one.

   Index HEALTH (:degraded?, :degraded, :warnings, :starved?, :edge-density)
   is read here rather than by each handler: it is the same
   `staleness/index-health` question for every read command. Probe every
   answer: a degraded classpath also makes NONEMPTY results incomplete,
   because dependency definitions are missing. The blind-scope hint still
   runs only for zero-hit results. Explicit :degraded? wins over the probe.

   Index DIVERGENCE (:index-divergence) is read here for the same reason, and
   only when the caller names a :file — the probe then answers about exactly
   the rows that caller is about to trust. It is attached ONLY when the file's
   rows disagree with disk; agreement and UNKNOWN are both silent. The freshness
   gate cannot see this: it compares content hashes, so it reports fresh over a
   row whose `line:` tag an older parse stamped."
  ([coll]
   (if-let [r (cerr/result-of coll)] (if (and (r/ok? r) (every? #{:count :qn} (keys (:ok r)))) {} {:result r}) {}))
  ([coll {:keys [scope scope-source indexed? index-probe index-reason index-root degraded? file]}]
   (let [resolved (config/resolve-scope-or-pwd scope)
         health   (staleness/index-health resolved)
         degraded (if (some? degraded?) degraded? (:degraded? health))
         drift    (when-not (str/blank? (str file))
                    (divergence/divergence
                     (divergence/default-divergence-probe resolved)
                     file))]
     (merge (attach-result-meta coll)
            (when (:diverged? drift) {:index-divergence drift})
            (scope-hint/scope-report
             (cond-> {:hit-count    (count coll)
                      :scope        resolved
                      :scope-source scope-source}
               (some? indexed?)               (assoc :indexed? indexed?)
               (some? index-probe)            (assoc :index-probe index-probe)
               index-reason                   (assoc :index-reason index-reason)
               index-root                     (assoc :index-root index-root)
               (some? degraded)               (assoc :degraded? degraded)
               (:degraded health)             (assoc :degraded (:degraded health))
               (seq (:warnings health))        (assoc :warnings (:warnings health))
               (:log-path health)              (assoc :log-path (:log-path health))
               (some? (:starved? health))     (assoc :starved? (:starved? health))
               (some? (:edge-density health)) (assoc :edge-density (:edge-density health))))))))

(defn coerce-edge-list
  "Coerce `v` to a vector of edge maps normalized to {:from :to} strings.

   Accepts:
     - vec of {:from :to} maps (preferred)
     - vec of {:caller :callee} maps (synonym — verify-isomorphism handles both)
     - vec of [from to] pairs (JSON array-of-arrays)

   Drops malformed / blank entries. Returns [] on nil or non-sequential input."
  [v]
  (cond
    (nil? v) []
    (sequential? v)
    (into []
          (keep (fn [e]
                  (cond
                    (map? e)
                    (let [f (or (:from e) (get e "from")
                                (:caller e) (get e "caller"))
                          t (or (:to e) (get e "to")
                                (:callee e) (get e "callee"))]
                      (when (and (string? f) (string? t)
                                 (not (str/blank? f)) (not (str/blank? t)))
                        {:from (str/trim f) :to (str/trim t)}))

                    (and (sequential? e) (= 2 (count e))
                         (every? string? e))
                    (let [[f t] e]
                      (when (and (not (str/blank? f)) (not (str/blank? t)))
                        {:from (str/trim f) :to (str/trim t)})))))
          v)
    :else []))

(defn summarize-last-result
  "Flatten a {:result {...} :at long} snapshot entry into a JSON-friendly map.
   Strips hive-dsl Result envelope keys so MCP consumers see a flat shape."
  [{:keys [result at]}]
  (when result
    (cond-> {:at at}
      (contains? result :ok)    (assoc :ok    (:ok result))
      (contains? result :error) (assoc :error (:error result)
                                       :data  (dissoc result :error)))))