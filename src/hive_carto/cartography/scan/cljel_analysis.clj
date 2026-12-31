;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.cljel-analysis
  "L0 pure projections: clojure-elisp analyzer ASTs -> carto edge graphs.

   The Promote stage for cljel SEMANTIC edges (the tier above node indexing,
   which scan already lands via the parser pool). Given a seq of top-level AST
   nodes as produced by `clojure-elisp.analyzer`, project two graphs in the
   SAME shapes the LSP pipeline emits, so they drop UNCHANGED into the shared
   collectors — `edge/collect-call-edges` and `collect/collect-proto-edges`.
   That substitutability is the Liskov story made concrete: a cljel-derived
   call-graph stands in for the clojure-lsp call-graph everywhere the collector
   consumes one, and the collector never learns the dialect.

     call-graph  -> [{:caller-ns :caller-fn :callee-ns :callee-fn} ...]
     proto-graph -> {:impls [{:impl-ns :impl-name :protocol-ns :protocol-name} ...]}

   Pure: operates only on plain AST maps. NO clojure-elisp dependency (the
   analyzer/reader bridge lives in scan.adapters/CljelAnalysisSource, the L6
   composition root), NO IO, NO state. Trivially testable with hand-built AST
   maps — see cljel_analysis_test.

   AST contract (clojure-elisp.analyzer): every node is a map with `:op` and an
   `:env {:ns :aliases :defs ...}`. A call site is
   `{:op :invoke :fn {:op :var :name sym :ns resolved-ns-sym}}`; the analyzer
   resolves same-namespace (pre-scan) and aliased (`o/f` -> `other.lib/f`)
   callees, so a `:var` node's `:ns` is authoritative. `:op :local` marks a
   lexical binding and is skipped. Protocol impls surface as
   `:defrecord`/`:deftype {:name :protocols [{:protocol sym}]}` and
   `:extend-type`/`:extend-protocol {:type sym :protocols [...]}`; the
   `:protocol` and `:type` symbols are NOT ns-resolved, so we expand them
   against the node's `:env` (aliases first, else the current ns).")

;; =============================================================================
;; Op vocabulary (OCP: extend these sets as analyzer coverage grows)
;; =============================================================================

(def caller-ops
  "Top-level AST ops whose body carries call sites attributable to a NAMED
   caller qn. Excludes top-level `:invoke` (a side-effecting form with no caller
   identity — matches the LSP call-graph, which has no file-level callers) and
   value-defs (`:defvar-elisp`/`:defcustom`/`:defgroup` — low intra-project call
   yield). Open for extension: add ops here without touching the projection."
  #{:defn :defn- :def :defmacro :cl-defun :cl-defmacro :define-minor-mode})

(def impl-ops
  "Top-level AST ops that declare a protocol-implementation edge."
  #{:defrecord :deftype :extend-type :extend-protocol})

(def value-def-heads
  "Top-level heads that define an Emacs VARIABLE under its literal name. The
   analyzer's pre-scan collects only defn/defn-/def/defonce, so a reference to
   one of these leaves analysis as a `:var` node with no `:ns`, exactly like a
   reference to an elisp built-in (`length`, `message`). `value-defs` tells
   the two apart: a name defined here resolves, a built-in does not."
  #{'defvar 'defvar-local 'defcustom 'defconst})

(defn value-defs
  "Extern entries {literal-sym {:ns ns-sym :name literal-sym}} for every
   top-level `value-def-heads` form in `forms`. The name is kept as written:
   the compiler emits a defvar/defcustom name without namespace mangling, and
   the scan indexes the form under that same name (`<ns>/<literal-sym>`), so
   the edge lands on the indexed node. Merge into the `ast->call-graph`
   extern."
  [ns-sym forms]
  (into {}
        (for [form forms
              :when (and (seq? form)
                         (contains? value-def-heads (first form))
                         (symbol? (second form)))]
          [(second form) {:ns ns-sym :name (second form)}])))

(defn mangled-def-aliases
  "Alias `defs` {short-sym def-info} under their runtime elisp names.
   `qualify` is injected (fn [short-sym {:ns ns-sym} private?] -> elisp-name
   string, the emitter's ns-qualify-name); both the public `-` and private `--`
   separators are generated per def. Returns
   {:defs-aliases {mangled-sym def-info}   — merge into the analyzer :defs env
    :demangle     {mangled-sym short-sym}} — invert emitted callee names."
  [qualify ns-sym defs]
  (reduce-kv
   (fn [acc short-sym info]
     (reduce (fn [a private?]
               (let [m (symbol (qualify short-sym {:ns ns-sym} private?))]
                 (-> a
                     (assoc-in [:defs-aliases m] info)
                     (assoc-in [:demangle m] short-sym))))
             acc
             [true false]))
   {:defs-aliases {} :demangle {}}
   defs))

(defn mangled->qn-map
  "Batch-level extern map {mangled-sym {:ns ns-sym :name short-sym}} over
   `ns->defs` {ns-sym defs-map}. `qualify` as in `mangled-def-aliases`; both
   the public `-` and private `--` runtime names are generated per def.
   Collisions resolve last-wins (best-effort)."
  [qualify ns->defs]
  (reduce-kv
   (fn [acc ns-sym defs]
     (reduce-kv
      (fn [a short-sym _info]
        (reduce (fn [a' private?]
                  (assoc a' (symbol (qualify short-sym {:ns ns-sym} private?))
                         {:ns ns-sym :name short-sym}))
                a
                [true false]))
      acc
      defs))
   {}
   ns->defs))

(defn reverse-munge-callee
  "Recover a cljel edge whose `:callee-fn` is the SHORT name while the def is
   indexed under the fully-munged runtime name (e.g. a `(cl-defun ns-foo …)`
   authored with the ns-prefix baked in). RECALL-ONLY: returns the edge
   UNCHANGED unless a real def with the reverse-munged literal name exists in
   the callee ns, so it never fabricates an edge. `qualify` is the emitter's
   ns-qualify-name; `ns->defs` is {ns-sym defs-map}."
  [qualify ns->defs {:keys [callee-ns callee-fn] :as edge}]
  (let [names (get ns->defs callee-ns)]
    (if (or (nil? names) (contains? names callee-fn))
      edge
      (let [cands (cond-> (mapv #(symbol (qualify callee-fn {:ns callee-ns} %)) [false true])
                    (.startsWith (name callee-fn) "-")
                    (conj (symbol (subs (name callee-fn) 1))))]
        (if-let [hit (some #(when (contains? names %) %) cands)]
          (assoc edge :callee-fn hit)
          edge)))))

;; =============================================================================
;; Call-graph projection
;; =============================================================================

(defn- node?
  [x]
  (and (map? x) (contains? x :op)))

(defn var-refs
  "Every resolved `{:op :var}` callee reference reachable anywhere under `node`.
   Skips `:op :local` (lexical bindings). Env subtrees never hold `:var` nodes,
   so a whole-node walk is safe regardless of which key holds a form's body."
  [node]
  (->> (tree-seq coll? seq node)
       (filter #(and (node? %) (= :var (:op %)) (:ns %) (:name %)))))

(defn var-nodes
  "Every `{:op :var}` node with a `:name` reachable anywhere under `node`,
   resolved (has `:ns`) or not. Skips `:op :local` (lexical bindings)."
  [node]
  (->> (tree-seq coll? seq node)
       (filter #(and (node? %) (= :var (:op %)) (:name %)))))

(defn- caller-of
  "The `{:caller-ns :caller-fn}` identity for a top-level node, or nil when the
   node is not a caller-op or carries a non-symbol name."
  [n]
  (when (and (caller-ops (:op n)) (symbol? (:name n)))
    {:caller-ns (get-in n [:env :ns]) :caller-fn (:name n)}))

(defn ast->call-graph
  "Project analyzer ASTs into an LSP-shaped call-graph — a distinct seq of
   `{:caller-ns :caller-fn :callee-ns :callee-fn}`. `extern` (optional) is a
   `mangled->qn-map`: a `:var` node the analyzer left unresolved (no `:ns`)
   resolves through it, else drops. Self-references and qns absent from the
   index are left for `edge/collect-call-edges` to drop (it already skips
   self-edges and unresolved names)."
  ([asts] (ast->call-graph asts {}))
  ([asts extern]
   (distinct
    (for [n asts
          :let [c (caller-of n)] :when c
          v (var-nodes n)
          :let [r (if (:ns v) v (get extern (:name v)))]
          :when r]
      (assoc c :callee-ns (:ns r) :callee-fn (:name r))))))

;; =============================================================================
;; Proto-graph projection
;; =============================================================================

(defn- resolve-sym
  "Resolve a possibly-aliased or bare symbol to `[ns-str name-str]` using `env`.
   A qualified sym's namespace part is expanded via `:aliases` when known, else
   taken literally; a bare sym takes the current `:ns`."
  [sym env]
  (let [nm      (name sym)
        ns-part (namespace sym)]
    (if ns-part
      [(str (get (:aliases env) (symbol ns-part) ns-part)) nm]
      [(some-> (:ns env) str) nm])))

(defn- impls-of
  "Project one impl-declaring node into `{:impl-ns :impl-name :protocol-ns
   :protocol-name}` entries — one per implemented protocol."
  [n]
  (let [env (:env n)
        [impl-ns impl-name]
        (case (:op n)
          (:defrecord :deftype)           [(some-> (:ns env) str) (some-> (:name n) name)]
          (:extend-type :extend-protocol) (resolve-sym (:type n) env))]
    (for [{:keys [protocol]} (:protocols n)
          :when (and protocol impl-name)
          :let  [[p-ns p-name] (resolve-sym protocol env)]]
      {:impl-ns impl-ns :impl-name impl-name
       :protocol-ns p-ns :protocol-name p-name})))

(defn ast->proto-graph
  "Project analyzer ASTs into an LSP-shaped proto-graph:
   `{:impls [{:impl-ns :impl-name :protocol-ns :protocol-name} ...]}`. Drops into
   `collect/collect-proto-edges` unchanged (Liskov)."
  [asts]
  {:impls (into []
                (comp (filter #(impl-ops (:op %)))
                      (mapcat impls-of)
                      (distinct))
                asts)})