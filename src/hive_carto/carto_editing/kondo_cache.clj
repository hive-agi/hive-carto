;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.kondo-cache
  "In-memory cross-reference index powered by clj-kondo analysis.

   Replaces slow Milvus tag-filter queries (~30s cold) with fast
   in-memory lookups (~2-5s full analysis, O(1) subsequent queries).

   Gracefully degrades when clj-kondo.core is not on classpath."
  (:require [hive-carto.carto-editing.bridges :as bridges]
            [hive-spi.log.ports :as log]))

;; =============================================================================
;; Cache Atom
;; =============================================================================

(defonce ^:private cache
  (atom {:analysis    nil       ;; raw clj-kondo analysis map
         :var-index   {}        ;; {[ns name] -> [usage-maps...]} for fast lookup
         :def-index   {}        ;; {[ns name] -> def-map} for fast lookup
         :ns-graph    {}        ;; {from-ns -> #{to-ns}} dependency graph
         :analyzed-at nil       ;; timestamp
         :paths       nil}))    ;; what was analyzed

;; =============================================================================
;; Index Building (O(N) on analysis size)
;; =============================================================================

(defn- build-var-index
  "Group var-usages by [to-ns name] for O(1) caller lookups."
  [var-usages]
  (group-by (fn [u] [(str (:to u)) (str (:name u))]) var-usages))

(defn- build-def-index
  "Index var-definitions by [ns name] for O(1) definition lookups."
  [var-definitions]
  (into {} (map (fn [d] [[(str (:ns d)) (str (:name d))] d])) var-definitions))

(defn- build-ns-graph
  "Build {from-ns -> #{to-ns}} dependency graph from namespace-usages."
  [namespace-usages]
  (reduce (fn [g u] (update g (str (:from u)) (fnil conj #{}) (str (:to u))))
          {} namespace-usages))

;; =============================================================================
;; Analysis
;; =============================================================================

(defn analyze!
  "Run clj-kondo analysis on `paths` and build in-memory cross-reference index.

   Uses bridges/try-resolve to lazily load clj-kondo.core/run! — no
   compile-time dependency on clj-kondo.

   Options:
     :scope — project scope identifier (for logging)

   Returns {:ok {:var-usages N :var-definitions N :namespaces N :elapsed-ms N}}
   or {:error str} when clj-kondo is unavailable or analysis fails."
  [paths & {:keys [scope]}]
  (if-let [kondo-run! (bridges/try-resolve 'clj-kondo.core/run!)]
    (try
      (let [start    (System/currentTimeMillis)
            result   (kondo-run! {:lint   paths
                                  :config {:analysis true
                                           :output   {:analysis {:var-usages true}}}
                                  :skip-lint true})
            analysis (:analysis result)
            var-usages       (or (:var-usages analysis) [])
            var-definitions  (or (:var-definitions analysis) [])
            namespace-usages (or (:namespace-usages analysis) [])
            var-idx  (build-var-index var-usages)
            def-idx  (build-def-index var-definitions)
            ns-graph (build-ns-graph namespace-usages)
            elapsed  (- (System/currentTimeMillis) start)]
        (reset! cache {:analysis    analysis
                       :var-index   var-idx
                       :def-index   def-idx
                       :ns-graph    ns-graph
                       :analyzed-at (System/currentTimeMillis)
                       :paths       (vec paths)
                       :findings    (:findings result)})
        (log/info "kondo-cache: analyzed" (count paths) "paths in" elapsed "ms"
                  (when scope (str " [scope=" scope "]"))
                  "— var-usages:" (count var-usages)
                  "var-defs:" (count var-definitions)
                  "namespaces:" (count (:namespace-definitions analysis)))
        {:ok {:var-usages      (count var-usages)
              :var-definitions (count var-definitions)
              :namespaces      (count (:namespace-definitions analysis))
              :elapsed-ms      elapsed}})
      (catch Exception e
        (log/error "kondo-cache: analysis failed:" (ex-message e))
        {:error (str "clj-kondo analysis failed: " (ex-message e))}))
    (do
      (log/warn "kondo-cache: clj-kondo.core not on classpath, skipping analysis")
      {:error "clj-kondo.core not on classpath"})))

(defn analyze
  "Pure variant of `analyze!`: run clj-kondo live over `paths` and RETURN the
   resolved analysis maps directly, without touching the shared cache atom.

   Same clj-kondo invocation as `analyze!`, so :var-usages carry the fully
   alias/:refer/FQ-resolved :to + :name of each reference and the enclosing
   :from + :from-var — the raw material for on-demand reference finding that
   does not depend on stored KG edges.

   Returns {:var-usages [..] :var-definitions [..] :namespace-usages [..]
            :namespace-definitions [..]} on success, or {:error str} when
   clj-kondo is unavailable or the run throws."
  [paths]
  (if-let [kondo-run! (bridges/try-resolve 'clj-kondo.core/run!)]
    (try
      (let [{:keys [analysis]} (kondo-run! {:lint      (vec paths)
                                            :config    {:analysis true
                                                        :output   {:analysis {:var-usages true}}}
                                            :skip-lint true})]
        {:var-usages            (or (:var-usages analysis) [])
         :var-definitions       (or (:var-definitions analysis) [])
         :namespace-usages      (or (:namespace-usages analysis) [])
         :namespace-definitions (or (:namespace-definitions analysis) [])})
      (catch Exception e
        {:error (str "clj-kondo analysis failed: " (ex-message e))}))
    {:error "clj-kondo.core not on classpath"}))

(defn analyze-keywords
  "Run clj-kondo live over `paths` with KEYWORD analysis and return its rows,
   without touching the shared cache atom.

   Each row carries the keyword's resolved :ns (`::kw` and `::alias/kw` already
   resolved through the ns form, `:clj-kondo/unknown-namespace` for an unknown
   alias), :name, :alias, :auto-resolved, the enclosing :from + :from-var, and
   :filename/:row/:col. Keywords inside strings and comments are not rows.

   Returns {:keywords [..]} on success, or {:error str} when clj-kondo is
   unavailable or the run throws."
  [paths]
  (if-let [kondo-run! (bridges/try-resolve 'clj-kondo.core/run!)]
    (try
      (let [{:keys [analysis]} (kondo-run! {:lint      (vec paths)
                                            :config    {:analysis {:keywords true}
                                                        :output   {:analysis {:keywords true}}}
                                            :skip-lint true})]
        {:keywords (or (:keywords analysis) [])})
      (catch Exception e
        {:error (str "clj-kondo analysis failed: " (ex-message e))}))
    {:error "clj-kondo.core not on classpath"}))

;; =============================================================================
;; Query Functions (O(1) via hash lookup, nil-safe when cache is empty)
;; =============================================================================

(defn callers
  "Query callers of a function identified by `ns-str` and `fn-name-str`.

   Returns a vector of maps:
     [{:file :row :col :from-ns :from-var :alias :arity} ...]
   or [] when cache is empty / no callers found."
  [ns-str fn-name-str]
  (let [usages (get-in @cache [:var-index [ns-str fn-name-str]])]
    (mapv (fn [u]
            {:file     (:filename u)
             :row      (:row u)
             :col      (:col u)
             :from-ns  (str (:from u))
             :from-var (str (:from-var u))
             :alias    (:alias u)
             :arity    (:arity u)})
          (or usages []))))

(defn callees
  "Query what function `ns-str/fn-name-str` calls.

   Filters var-usages where :from = ns and :from-var = fn-name.

   Returns a vector of maps:
     [{:to-ns :name :file :row :col :alias} ...]
   or [] when cache is empty / no callees found."
  [ns-str fn-name-str]
  (let [analysis (:analysis @cache)
        usages   (or (:var-usages analysis) [])
        ns-sym   (symbol ns-str)
        fn-sym   (symbol fn-name-str)]
    (into []
          (comp
           (filter (fn [u] (and (= (:from u) ns-sym)
                                (= (:from-var u) fn-sym))))
           (map (fn [u]
                  {:to-ns (str (:to u))
                   :name  (str (:name u))
                   :file  (:filename u)
                   :row   (:row u)
                   :col   (:col u)
                   :alias (:alias u)})))
          usages)))

(defn definition
  "Get the definition location for `ns-str/fn-name-str`.

   Returns a map:
     {:file :row :col :end-row :end-col :arglists :doc :private?}
   or nil when not found."
  [ns-str fn-name-str]
  (when-let [d (get-in @cache [:def-index [ns-str fn-name-str]])]
    {:file     (:filename d)
     :row      (:row d)
     :col      (:col d)
     :end-row  (:end-row d)
     :end-col  (:end-col d)
     :arglists (:arglist-strs d)
     :doc      (:doc d)
     :private? (boolean (:private d))}))

(defn dependents
  "Namespaces that require `ns-str`.

   Inverts the ns-graph: finds all from-ns where to-ns includes ns-str.
   Returns a set of namespace strings or #{}."
  [ns-str]
  (let [graph (:ns-graph @cache)]
    (into #{}
          (comp
           (filter (fn [[_from-ns to-nss]] (contains? to-nss ns-str)))
           (map key))
          graph)))

(defn unused-requires
  "Unused requires in `file-path` based on clj-kondo findings.

   Returns a vector of {:ns :row :col} maps for :unused-namespace findings
   matching `file-path`, or nil when findings are unavailable."
  [file-path]
  (when-let [findings (:findings @cache)]
    (into []
          (comp
           (filter (fn [f]
                     (and (= (:type f) :unused-namespace)
                          (= (:filename f) file-path))))
           (map (fn [f]
                  {:ns  (str (:ns f))
                   :row (:row f)
                   :col (:col f)})))
          findings)))

;; =============================================================================
;; Cache Management
;; =============================================================================

(defn cache-status
  "Return cache health information."
  []
  (let [c @cache]
    {:analyzed?       (some? (:analysis c))
     :analyzed-at     (:analyzed-at c)
     :var-usages      (count (:var-usages (:analysis c)))
     :var-definitions (count (:var-definitions (:analysis c)))
     :paths           (:paths c)}))

(defn invalidate!
  "Clear the cache. Call after file edits to force re-analysis."
  []
  (reset! cache {:analysis    nil
                 :var-index   {}
                 :def-index   {}
                 :ns-graph    {}
                 :analyzed-at nil
                 :paths       nil
                 :findings    nil})
  (log/debug "kondo-cache: invalidated")
  :ok)
