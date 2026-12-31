;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.refs
  "Handler for `carto refs` — exact-symbol cross-scope body-reference finder.

   By default answers from the stored KG's :depends-on edges (as fresh as the
   last scan). With :source live or both it runs clj-kondo LIVE over the target
   scopes' source (via kondo-cache/analyze — independent of stored KG edges, so
   it works even when carto scan edges are empty or the scope is unscanned),
   under a small JVM-wide permit bulkhead. Returns the resolved body/:refer
   references to a symbol, with the target's own def sites kept separate. This
   is the reference-gate primitive: 'every reference to symbol X across scopes
   [..]', literal (not semantic), defs distinguishable."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.kondo-cache :as kc]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common
             :refer [text-result error-result]]
            [hive-carto.cartography.keyword-refs :as kwr]
            [hive-carto.cartography.refs :as refs]
            [hive-carto.cartography.search-paths :as sp]
            [clojure.set :as set]
            [hive-carto.cartography.refs-kg :as refs-kg]
            [hive-carto.cartography.handlers.scope-hint :as scope-hint]
            [rewrite-clj.zip :as z]
            [hive-carto.cartography.handlers.kg-queries :as kgq]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.answer-rows :as answer-rows]))

(defn- existing-search-paths
  "Source dirs of one scope that exist on disk, or nil when none do."
  [scope]
  (not-empty (filterv #(.isDirectory (java.io.File. (str %)))
                      (sp/scope->search-paths scope))))

(defn- collect-paths
  "Resolve the command's scope inputs to concrete ABSOLUTE source dirs.
   Multi-scope via :scopes; otherwise the single-scope/:paths/:file resolver.
   A scope whose roots are all absent from disk counts as unresolved, and an
   aggregate root is refused with its child project ids.
   Returns {:paths [..] :scopes [..] :unresolved [..]} or {:error msg}."
  [{:keys [scopes] :as params}]
  (if (seq scopes)
    (let [pairs      (map (fn [s] [s (existing-search-paths s)]) scopes)
          resolved   (into [] (comp (filter second) (mapcat second) (distinct)) pairs)
          ok-scopes  (into [] (comp (filter second) (map first)) pairs)
          unresolved (into [] (comp (remove second) (map first)) pairs)
          aggregate  (some (fn [s] (when-let [cs (sp/aggregate-children s)] [s cs])) unresolved)]
      (cond
        (seq resolved)
        {:paths resolved :scopes ok-scopes :unresolved unresolved}

        aggregate
        {:error (str "carto refs: " (apply sp/aggregate-root-error aggregate))}

        :else
        {:error (str "carto refs: could not resolve any of :scopes " (pr-str (vec scopes))
                     " to a project directory.")}))
    (let [{:keys [paths error]} (sp/resolve-search-paths params)]
      (if error
        {:error error}
        {:paths  paths
         :scopes [(config/resolve-scope-or-pwd (or (:scope params) (:directory params)))]}))))

(defn- enrich-context
  "Best-effort: attach :context (the trimmed source line at :line) to each hit,
   reading each distinct file once. Preserves hit order; hits whose file cannot
   be read are returned unchanged."
  [hits]
  (let [cache (reduce (fn [m f]
                        (if (contains? m f)
                          m
                          (assoc m f (try (vec (str/split-lines (slurp f)))
                                          (catch Exception _ nil)))))
                      {} (map :file hits))]
    (mapv (fn [h]
            (let [lines (get cache (:file h))
                  ln    (when lines (get lines (dec (:line h))))]
              (cond-> h ln (assoc :context (str/trim ln)))))
          hits)))

(defn- resolve-source
  "Coerce the :source selector to :live | :kg | :both (default :kg)."
  [s]
  (case (some-> s name str/lower-case)
    "live" :live
    "both" :both
    :kg))

(def ^:private live-permits
  "How many live clj-kondo analyses may run at once across the JVM."
  2)

(def ^:private live-acquire-timeout-ms
  "How long a live analysis waits for a permit before failing."
  2000)

(defonce ^:private ^java.util.concurrent.Semaphore live-bulkhead
  (java.util.concurrent.Semaphore. (int live-permits) true))

(defn- with-live-permit
  "Call `f` holding one live-analysis permit and return its value. When no
   permit frees within `live-acquire-timeout-ms`, return {:error msg} without
   calling `f`; the message names the retry and the :source \"kg\" alternative."
  [f]
  (if (.tryAcquire live-bulkhead (long live-acquire-timeout-ms)
                   java.util.concurrent.TimeUnit/MILLISECONDS)
    (try
      (admission/check-cancelled!)
      (f)
      (finally (.release live-bulkhead)))
    {:error (str "carto refs: live analysis is busy (" live-permits " concurrent clj-kondo "
                 "runs already in flight, no permit freed within " live-acquire-timeout-ms
                 " ms). Nothing was analysed; retry in a few seconds, or pass :source \"kg\" "
                 "to answer from stored edges now.")}))

(defn- shown-refs
  "Apply :limit then :context enrichment to a report's reference vector."
  [references {:keys [limit context]}]
  (let [lim   (when (number? limit) (long limit))
        shown (cond->> references lim (take lim))]
    (if (false? context) (vec shown) (enrich-context (vec shown)))))

(defn- report->result
  "Build the carto_refs text-result for a single-source report.

   Carries :scope-source, and on a zero-reference result folds the
   cwd-guessed-scope clause into :hint alongside any ambiguity hint — a 0 from
   a scope nobody named is not evidence the symbol is unreferenced."
  [source target-str report {:keys [limit scopes unresolved scope-source] :as params}]
  (let [{:keys [references definitions ambiguous-namespaces] resolved :target} report
        lim         (when (number? limit) (long limit))
        ambiguous?  (seq ambiguous-namespaces)
        amb-hint    (when ambiguous?
                      (str "target matched " (count ambiguous-namespaces)
                           " namespaces; qualify as ns/name for a precise result"))
        scope-hint* (scope-hint/zero-hit-hint
                     {:hit-count    (count references)
                      :scope        (str/join ", " (map str scopes))
                      :scope-source scope-source})
        hint        (some->> [scope-hint* amb-hint] (remove nil?) seq (str/join " "))]
    (text-result
     (cond-> {:command      "carto_refs"
              :source       source
              :target       target-str
              :resolved     resolved
              :scopes       scopes
              :scope-source scope-source
              :count        (count references)
              :definitions  definitions
              :references   (shown-refs references params)}
       (and lim (> (count references) lim)) (assoc :truncated true)
       (seq unresolved)                     (assoc :unresolved-scopes unresolved)
       ambiguous?                           (assoc :ambiguous-namespaces ambiguous-namespaces)
       hint                                 (assoc :hint hint)))))

(defn- self-reference?
  "True when a hit's enclosing def is the referenced target itself."
  [hit]
  (= (:qn hit) (str (:ref-to hit) "/" (:name hit))))

(defn- edge-callers
  "Set of enclosing-def qns referencing the target, minus top-level (ns-form
   :refer) mentions and self-references, neither of which the stored def->def
   :depends-on edges represent."
  [report]
  (into #{} (comp (remove :top-level?) (remove self-reference?) (map :qn))
        (:references report)))

(def ^:private occurrence-key-fields
  "Exact identity fields for a stored/live call-site comparison."
  [:file :line :col :qn :target])

(def ^:private coordinate-fields
  "Location subset surfaced in parity coverage diagnostics."
  [:file :line :col])

(defn- parity-entry
  "Project a ReferenceHit into one explicit occurrence identity value."
  [hit]
  {:file   (:file hit)
   :line   (:line hit)
   :col    (:col hit)
   :qn     (:qn hit)
   :target (str (:ref-to hit) "/" (:name hit))})

(defn- complete-occurrence?
  "True only when an occurrence has every exact-parity identity field."
  [entry]
  (every? (comp some? entry) occurrence-key-fields))

(defn- complete-coordinates?
  "True when an occurrence has every source-location coordinate."
  [entry]
  (every? (comp some? entry) coordinate-fields))

(defn- sorted-occurrences
  "Stable source-order rendering for parity entries."
  [entries]
  (->> entries
       (sort-by (juxt :file :line :col :qn :target))
       vec))

(defn- coordinate-coverage
  "Report which location fields are absent, without inferring equality."
  [entries]
  (let [missing (into {}
                      (keep (fn [field]
                              (let [n (count (remove #(some? (get % field)) entries))]
                                (when (pos? n) [field n]))))
                      coordinate-fields)]
    {:total    (count entries)
     :complete (count (filter complete-coordinates? entries))
     :missing  missing}))

(defn occurrence-parity
  "Compare non-top-level live and stored references at call-site granularity.

   A match requires file, line, column, caller qn, and resolved target. Legacy
   stored edges missing any key remain in :only-kg and make :complete? false;
   nil coordinates never count as an exact match. Self-references are excluded
   from both sides and listed under :self-references."
  [live-report kg-report]
  (let [edge-refs     (fn [report] (remove :top-level? (:references report)))
        self-refs     (mapv parity-entry (filter self-reference? (edge-refs live-report)))
        live-all      (mapv parity-entry (remove self-reference? (edge-refs live-report)))
        kg-all        (mapv parity-entry (remove self-reference? (edge-refs kg-report)))
        live-complete (set (filter complete-occurrence? live-all))
        kg-complete   (set (filter complete-occurrence? kg-all))
        agree         (set/intersection live-complete kg-complete)
        only-live     (set/difference (set live-all) agree)
        only-kg       (set/difference (set kg-all) agree)
        live-coverage (coordinate-coverage live-all)
        kg-coverage   (coordinate-coverage kg-all)
        complete?     (every? complete-occurrence? (concat live-all kg-all))]
    {:granularity         :occurrence
     :key                 occurrence-key-fields
     :complete?           complete?
     :ok?                 (and complete? (empty? only-live) (empty? only-kg))
     :coordinate-coverage {:live live-coverage :kg kg-coverage}
     :counts              {:live      (count live-all)
                           :kg        (count kg-all)
                           :agree     (count agree)
                           :only-live (count only-live)
                           :only-kg   (count only-kg)
                           :self      (count self-refs)}
     :self-references     (sorted-occurrences self-refs)
     :agree               (sorted-occurrences agree)
     :only-live           (sorted-occurrences only-live)
     :only-kg             (sorted-occurrences only-kg)}))

(defn- both->result
  "Build the carto_refs text-result for :both — live references for display plus a
   caller-set cross-check and exact occurrence parity.

   Carries :scope-source so a cross-check run over a cwd-guessed scope is
   attributable; the parity hints keep priority over the scope clause because a
   parity gap explains the numbers more precisely."
  [target-str live-rep kg-rep {:keys [scopes unresolved scope-source] :as params}]
  (let [live-qns             (edge-callers live-rep)
        kg-qns               (edge-callers kg-rep)
        caller-agree         (set/intersection live-qns kg-qns)
        caller-only-live     (vec (sort (set/difference live-qns kg-qns)))
        caller-only-kg       (vec (sort (set/difference kg-qns live-qns)))
        parity               (occurrence-parity live-rep kg-rep)
        occurrence-only-live (:only-live parity)
        occurrence-only-kg   (:only-kg parity)
        hint                 (cond
                               (not (:complete? parity))
                               "occurrence parity incomplete: one source lacks file, line, or column. Missing coordinates stay unmatched; re-scan to write call-site edges."

                               (seq occurrence-only-live)
                               (str (count occurrence-only-live) " call-site occurrence(s) found live but absent "
                                    "from stored :depends-on edges — re-scan the scope "
                                    "(carto scan) to close the edge-write gap")

                               (seq occurrence-only-kg)
                               (str (count occurrence-only-kg) " stored call-site occurrence(s) no longer exist live "
                                    "— re-scan the scope (carto scan) to remove stale edges")

                               :else
                               (scope-hint/zero-hit-hint
                                {:hit-count    (count (:references live-rep))
                                 :scope        (str/join ", " (map str scopes))
                                 :scope-source scope-source}))]
    (text-result
     (cond-> {:command      "carto_refs"
              :source       :both
              :target       target-str
              :resolved     (:target live-rep)
              :scopes       scopes
              :scope-source scope-source
              :count        {:live             (count (:references live-rep))
                             :kg               (count (:references kg-rep))
                             :agree            (count caller-agree)
                             :occurrence-agree (get-in parity [:counts :agree])}
              :definitions  (:definitions live-rep)
              :references   (shown-refs (:references live-rep) params)
              :cross-check  {:granularity :caller
                             :agree        (vec (sort caller-agree))
                             :only-live    caller-only-live
                             :only-kg      caller-only-kg}
              :parity       parity}
       (seq unresolved) (assoc :unresolved-scopes unresolved)
       hint             (assoc :hint hint)))))

(defn- scoped-report
  "`report` with its :references restricted to the tree a single absolute
   path `:scope` names (`kgq/scoped-rows`); unchanged under :scopes or a
   project-id scope."
  [report {:keys [scope scopes]}]
  (if (and report (empty? scopes))
    (update report :references kgq/scoped-rows scope)
    report))

(defn- row-paths-filter
  "The `:paths` ROW filter of a refs call, or nil when no :paths were given.
   Each path is resolved against the single scope's root. Under :scopes an
   absolute path is required, since there is no one root to resolve against.
   Answers {:filter (report -> report) :display [...]} or {:error msg}."
  [{:keys [paths scope scopes]}]
  (when (seq (if (string? paths) [paths] paths))
    (let [root  (when (empty? scopes) (kgq/answer-root scope))
          probe (kgq/paths-filter paths root :file [])]
      (if (:error probe)
        probe
        {:display (:paths-display probe)
         :filter  (fn [report]
                    (when report
                      (update report :references
                              #(:rows (kgq/paths-filter paths root :file %)))))}))))

(defn- live-report
  "clj-kondo reference-report over `paths`, run under the live bulkhead.
   {:report ...} or {:error ...}."
  [paths target-str]
  (with-live-permit
    (fn []
      (let [ana (reduce (fn [acc path]
                          (admission/check-cancelled!)
                          (let [part (kc/analyze [path])]
                            (admission/check-cancelled!)
                            (if (:error part)
                              (reduced part)
                              (merge-with into acc part))))
                        {} paths)]
        (if (:error ana)
          {:error (str "carto refs: " (:error ana)
                       " — clj-kondo is required for reference analysis.")}
          {:report (refs/find-references ana target-str)})))))

(defn- kg-report
  "Stored-edge reference-report across `scopes` (composite over per-scope KGSources)."
  [scopes target-str]
  {:report (refs/reference-report
            (refs/composite-source (map refs-kg/kg-source scopes))
            (refs/parse-target target-str))})

;; ============================================================================
;; Keyword targets (`:ns/name`, `:name`)
;; ============================================================================

(defn- top-level-spans
  "[{:head str|nil :line :col :end-line :end-col}] for the top-level forms of
   `file`, or nil when it cannot be read or parsed."
  [file]
  (try
    (let [root (z/of-string (slurp file) {:track-position? true})]
      (->> (iterate z/right root)
           (take-while some?)
           (mapv (fn [zloc]
                   (let [[[l c] [el ec]] (z/position-span zloc)
                         head            (when (= :list (z/tag zloc))
                                           (some-> (z/down zloc) z/string))]
                     {:head head :line l :col c :end-line el :end-col ec})))))
    (catch Exception _ nil)))

(defn- span-contains?
  "Does the end-exclusive span hold the 1-based position [line col]?"
  [{:keys [line col end-line end-col]} [l c]]
  (and (or (> l line) (and (= l line) (>= c col)))
       (or (< l end-line) (and (= l end-line) (< c end-col)))))

(defn- enrich-top-level-forms
  "Attach :form-head and :form-line to top-level keyword hits, parsing each
   distinct file once. A hit outside any def names only its namespace as :qn,
   so the enclosing top-level form (`(ext/register! ...)`, `(defmethod ...)`)
   is what makes it addressable. Best-effort: unparseable files add nothing."
  [hits]
  (let [spans (into {} (comp (filter :top-level?) (map :file) (distinct)
                             (map (fn [f] [f (top-level-spans f)])))
                    hits)]
    (mapv (fn [{:keys [file line col top-level?] :as h}]
            (if-let [form (and top-level? line col
                               (some #(when (span-contains? % [line col]) %)
                                     (get spans file)))]
              (cond-> (assoc h :form-line (:line form))
                (:head form) (assoc :form-head (:head form)))
              h))
          hits)))

(defn- keyword-live-report
  "clj-kondo keyword report over `paths`, run under the live bulkhead.
   {:report ...} or {:error ...}."
  [paths target]
  (with-live-permit
    (fn []
      (let [ana (kc/analyze-keywords paths)]
        (admission/check-cancelled!)
        (if (:error ana)
          {:error (str "carto refs: " (:error ana)
                       " (clj-kondo is required for keyword reference analysis).")}
          {:report (kwr/keyword-report (:keywords ana) target)})))))

(defn- keyword->result
  "Build the carto_refs text-result for a keyword target. Keyword occurrences
   exist only in live analysis (stored edges are def-to-def), so a :kg or
   :both request is answered live and says so in :hint."
  [target-str report requested-source {:keys [limit context scopes unresolved scope-source]}]
  (let [{:keys [references] resolved :target} report
        lim        (when (number? limit) (long limit))
        shown      (cond->> references lim (take lim))
        shown      (cond-> (enrich-top-level-forms (vec shown))
                     (not (false? context)) enrich-context)
        unres      (:unresolved report)
        src-hint   (when (not= :live requested-source)
                     (str "keyword occurrences are not stored as KG edges; answered from "
                          "live clj-kondo analysis instead of :" (name requested-source) "."))
        unres-hint (when (seq unres)
                     (str (count unres) " auto-resolved keyword(s) named "
                          (pr-str (:name resolved)) " use an alias clj-kondo could not "
                          "resolve; listed in :unresolved-auto-resolved, not counted."))
        zero-hint  (scope-hint/zero-hit-hint
                    {:hit-count    (count references)
                     :scope        (str/join ", " (map str scopes))
                     :scope-source scope-source})
        hint       (some->> [src-hint unres-hint zero-hint] (remove nil?) seq (str/join " "))]
    (text-result
     (cond-> {:command      "carto_refs"
              :source       :live
              :target       target-str
              :target-kind  :keyword
              :resolved     resolved
              :scopes       scopes
              :scope-source scope-source
              :count        (count references)
              :references   shown}
       (and lim (> (count references) lim)) (assoc :truncated true)
       (seq unres)                          (assoc :unresolved-auto-resolved
                                                   (if (false? context) unres (enrich-context unres)))
       (seq unresolved)                     (assoc :unresolved-scopes unresolved)
       hint                                 (assoc :hint hint)))))

(defn- handle-keyword-refs
  "The keyword branch of `handle-carto-refs`."
  [target-str src params]
  (let [target (kwr/parse-keyword-target target-str)]
    (if (:auto-resolved? target)
      (error-result (str "carto refs: " (pr-str target-str) " is an auto-resolved keyword, which "
                         "means nothing outside the namespace it is written in. Ask for the "
                         "resolved spelling, e.g. " (pr-str (str ":your.ns/" (:name target)))
                         "; every ::" (:name target) " written in your.ns is found under it."))
      (let [{:keys [paths error scopes unresolved]} (collect-paths params)]
        (if error
          (error-result error)
          (let [{:keys [report error]} (keyword-live-report paths target)]
            (if error
              (error-result error)
              (keyword->result target-str report src
                               (assoc params :scopes scopes :unresolved unresolved)))))))))

(defn target-of
  "The target string a refs call names: `:qn`, else `:symbol`, else `:function`.
   \"\" when none is given."
  [{:keys [qn symbol function]}]
  (str (or qn symbol function)))

(defn handle-carto-refs
  "Find exact references to a symbol across scopes, from the stored KG and/or
   live analysis.

   Params:
     :qn      str  : target symbol, 'my.ns/foo' (QUALIFIED preferred) or 'foo';
                     or a KEYWORD literal, ':my.ns/foo' or ':foo' (unqualified
                     only). Keyword hits count code only (never strings or
                     comments), resolve `::foo` and `::alias/foo` through the ns
                     form, and are always answered live
     :symbol  str  \u2014 alias for :qn
     :function str \u2014 alias for :qn, the name the other qn commands accept
     :scope   str  \u2014 single project-id or abs path (auto-enriched from cwd).
                     An absolute path answers only references under it.
     :scopes  [str]\u2014 multiple project-ids/abs paths (cross-scope search)
     :paths   [str]\u2014 keep only references whose file lies under these paths,
                     each resolved relative to the scope root (absolute kept);
                     live analysis then walks only those directories
     :source  str  \u2014 :kg (stored :depends-on edges, default; as fresh as the
                     last scan) | :live (clj-kondo over the whole scope, for
                     unscanned scopes) | :both (live for display + a
                     live-vs-stored cross-check that surfaces missing/stale edges
                     and exact occurrence parity). Live analysis holds one of a
                     few JVM-wide permits and fails with a retry hint when none
                     frees in time.
     :limit   int  \u2014 cap the returned references (:count is the true total)
     :context bool \u2014 attach the source line to each hit (default true)

   Returns {:command \"carto_refs\" :source :target :resolved :scopes :count
            :definitions :references (:cross-check :parity) (:unresolved-scopes)
            (:ambiguous-namespaces :hint) (:truncated) (:paths)}.
   A keyword target adds :target-kind :keyword, gives each reference :keyword,
   :qn (enclosing def, or the ns plus :form-head/:form-line when top-level),
   :auto-resolved? and :alias, and lists unknown-alias `::x/foo` uses in
   :unresolved-auto-resolved."
  [{:keys [source] :as params}]
  (let [target-str (target-of params)
        src        (resolve-source source)
        pf         (row-paths-filter params)
        params     (cond-> params
                     (and pf (not (:error pf)))
                     (assoc :paths (answer-rows/resolve-paths
                                    (when (empty? (:scopes params)) (kgq/answer-root (:scope params)))
                                    (if (string? (:paths params)) [(:paths params)] (:paths params)))))
        narrow     (or (:filter pf) identity)
        with-paths (fn [res]
                     (if (and (:display pf) (map? res) (string? (:text res)))
                       (update res :text
                               #(let [m (json/read-str % :key-fn keyword)]
                                  (if (:error m) % (json/write-str (assoc m :paths (:display pf))))))
                       res))]
    (cond
      (str/blank? target-str)
      (error-result (str "carto refs: provide :qn (or :symbol) \u2014 the symbol to find references "
                         "to, e.g. \"my.ns/foo\" (qualified preferred) or \"foo\", or a keyword "
                         "literal such as \":my.ns/foo\"."))

      (:error pf)
      (error-result (str "carto refs: " (:error pf)))

      (kwr/keyword-target? target-str)
      (with-paths (handle-keyword-refs target-str (if (some? source) src :live) params))

      :else
      (let [{:keys [paths error scopes unresolved]} (collect-paths params)]
        (if error
          (error-result error)
          (let [params* (assoc params :scopes scopes :unresolved unresolved)
                kg-rep  #(narrow (scoped-report (:report (kg-report scopes target-str)) params))]
            (with-paths
              (if (= src :kg)
                (report->result :kg target-str (kg-rep) params*)
                (let [{:keys [report error]} (live-report paths target-str)]
                  (if error
                    (error-result error)
                    (if (= src :both)
                      (both->result target-str (narrow report) (kg-rep) params*)
                      (report->result :live target-str (narrow report) params*))))))))))))
