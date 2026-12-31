;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.common
  "Pure helpers for carto-editing propagation handlers.

   Lives below propagation.clj in the dependency tree. Every fn here is
   either pure or a thin lazy bridge to a structural / compression / scope
   helper that lives outside propagation. None of these are stubbed by the
   golden tests; tests stub the higher-level KG/vectordb primitives that
   live in `propagation.clj` itself."
  (:require [clojure.string :as str]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.cartography.scan.tags :as scan-tags]
            [hive-shape.fs.source-exts :as ext]
            [malli.core :as m]))

(defn resolve-fn
  "Resolve a symbol via requiring-resolve. Returns the var's fn or nil."
  [sym]
  (rescue nil
    (requiring-resolve sym)))

(defn fresh-file-analysis
  "Fresh single-file clj-kondo analysis map for `file` ({:var-usages [...]
   :namespace-definitions [...] ...}), or nil when clj-kondo is unavailable
   or the run fails. Bypasses the project-wide LSP analysis cache, which is
   stale immediately after a write."
  [file]
  (when-let [run! (resolve-fn 'clj-kondo.core/run!)]
    (try
      (:analysis (run! {:lint [(str file)] :config {:analysis true}}))
      (catch Exception _ nil))))

(defn callees-from-usages
  "Pure: kondo var-usage rows -> distinct {:ns :fn} callee maps for `fn-name`
   defined in `file-ns`. Skips the self-recursion edge."
  [usages file-ns fn-name]
  (->> usages
       (filter #(and (= (str (:from-var %)) fn-name)
                     (= (str (:from %)) file-ns)
                     (not (and (= (str (:to %)) file-ns)
                               (= (str (:name %)) fn-name)))))
       (map (fn [u] {:ns (str (:to u)) :fn (str (:name u))}))
       distinct
       vec))

(defn parse-qualified-name
  "Split 'ns/fn-name' into [ns fn-name]. Returns nil if not qualified."
  [qname]
  (let [parts (str/split (str qname) #"/")]
    (when (= 2 (count parts))
      parts)))

(defn file-uri->path
  "Strip file:// prefix from URI. Pure."
  [uri]
  (if (and (string? uri) (str/starts-with? uri "file://"))
    (subs uri 7)
    (str uri)))

(defn extract-tag
  "Extract value from a prefixed tag, e.g. (extract-tag \"qn:\" tags) -> \"some.ns/fn\"

   Re-export of `scan.tags/extract-tag`; must remain a var."
  [prefix tags]
  (scan-tags/extract-tag prefix tags))

(defn- strip-syntax-ext
  "`s` without its trailing Clojure-syntax extension, from the registry set.
   Longest match first, so .cljrs is not mistaken for .cljr."
  [s]
  (if-let [e (->> ext/clojure-syntax-exts
                  (sort-by (comp - count))
                  (some (fn [e] (when (str/ends-with? s e) e))))]
    (subs s 0 (- (count s) (count e)))
    s))

(defn derive-ns-from-file-path
  "Derive namespace from a src/ or test/ rooted file path. Returns string or nil.

   The extension comes off via `ext/clojure-syntax-exts`, so every dialect is
   stripped rather than only the three a literal spells."
  [file-path]
  (let [src-idx (or (str/index-of file-path "/src/")
                    (str/index-of file-path "/test/"))]
    (when src-idx
      (-> (subs file-path (+ src-idx 5))
          strip-syntax-ext
          (str/replace "/" ".")
          (str/replace "_" "-")))))

(defn get-outline
  "Get structural outline for a file. Returns outline map or nil.

   Resolved lazily through `resolve-fn` so tests can bridge
   'hive-carto.structural/outline to a stub. The facade names the namespace
   :ns; callers read :ns-name, so it is mirrored when absent."
  [file-path]
  (rescue nil
    (when-let [outline-fn (resolve-fn 'hive-carto.structural/outline)]
          (let [result (outline-fn {:file file-path})]
            (when-not (:error result)
              (cond-> result
                (and (map? result) (nil? (:ns-name result)) (:ns result))
                (assoc :ns-name (str (:ns result)))))))))

(defn form->signature
  "Compress a form to its structural signature: `digest/form->signature`, the
   one the scan writes, so the single-file index and a scan of the same file
   store the same content (and content-hash) at a form's canonical id."
  [form]
  (digest/form->signature form))

(defn form->entry-content
  "Build carto snippet content from a form. Pure."
  [form]
  (let [sig (form->signature form)]
    (cond-> sig
      (:docstring form)
      (str "\n  ;; " (subs (:docstring form)
                            0 (min 100 (count (:docstring form))))))))

(defn form->tags
  "Build carto tags for a form. The optional file path keeps incremental
   propagation addressable by the same file:/line: tags as a full scan.
   Qn synthesis matches the index writers (`digest/form->qn`)."
  ([ns-name form]
   (form->tags ns-name form nil))
  ([ns-name form file-path]
   (let [qualified (digest/form->qn ns-name form)
         form-name (last (str/split qualified #"\/"))
         form-type (name (or (:type form) :def))
         vis       (if (:private? form) "private" "public")]
     (cond-> ["carto"
              (str "ns:" ns-name)
              (str "form:" form-type)
              (str "vis:" vis)
              (str "qn:" qualified)
              (str "name:" form-name)]
       (string? file-path) (conj (str "file:" file-path))
       (integer? (:line form)) (conj (str "line:" (:line form)))))))

(defn inject-scope-tags
  "Inject project scope tags if scope injection is available."
  [tags project-id]
  (if-let [inject-fn (resolve-fn 'hive-mcp.tools.memory.scope/inject-project-scope)]
    (inject-fn (vec tags) project-id)
    (vec tags)))

(defn find-callers-from-call-graph
  "Find direct callers of a function from clj-kondo call-graph data. Pure."
  [call-graph target-ns target-fn]
  (let [ns-str (str target-ns)
        fn-str (str target-fn)]
    (->> call-graph
         (filter (fn [edge]
                   (and (= (str (:callee-ns edge)) ns-str)
                        (= (str (:callee-fn edge)) fn-str))))
         (mapv (fn [edge]
                 {:ns   (str (:caller-ns edge))
                  :fn   (str (:caller-fn edge))
                  :file (file-uri->path (str (:file edge)))
                  :line (:row edge)})))))

(defn find-callees-from-call-graph
  "Find direct callees of a function from clj-kondo call-graph data. Pure."
  [call-graph caller-ns caller-fn]
  (let [ns-str (str caller-ns)
        fn-str (str caller-fn)]
    (->> call-graph
         (filter (fn [edge]
                   (and (= (str (:caller-ns edge)) ns-str)
                        (= (str (:caller-fn edge)) fn-str))))
         (mapv (fn [edge]
                 {:ns   (str (:callee-ns edge))
                  :fn   (str (:callee-fn edge))
                  :file (file-uri->path (str (:file edge)))
                  :line (:row edge)})))))

(defn format-caller-line
  "Format a single caller for the impact warning message."
  [caller]
  (let [file-part (if (:file caller)
                    (let [path (:file caller)
                          ;; Shorten to relative path from src/
                          src-idx (or (str/index-of path "/src/")
                                      (str/index-of path "/test/"))]
                      (if src-idx
                        (subs path (inc src-idx))
                        path))
                    (:ns caller))
        line-part (when (:line caller) (str ":" (:line caller)))
        fn-part   (or (:fn caller) (:name caller))]
    (str "  - " file-part line-part " " fn-part)))

(defn format-impact-warning
  "Format the impact warning message for a changed function.
   Uses warning sign prefix for transparent piggyback delivery.
   Returns a string like:
   ⚠ shop.orders/process-order changed — 3 callers may need update:
     - src/shop/checkout.clj:42 finalize
     - src/shop/api.clj:88 handle-post"
  [fn-name callers]
  (let [header (str "⚠ " fn-name " changed — "
                    (count callers) " caller"
                    (when (not= 1 (count callers)) "s")
                    " may need update:")
        lines  (mapv format-caller-line callers)]
    (str header "\n" (str/join "\n" lines))))

(def OutlineForm
  "One outline form, as the structural outliner answers it."
  [:map
   [:name {:optional true} [:maybe :string]]
   [:type {:optional true} [:maybe :keyword]]
   [:dispatch {:optional true} [:maybe :string]]
   [:body-str {:optional true} [:maybe :string]]
   [:arities {:optional true} [:maybe [:sequential :any]]]
   [:docstring {:optional true} [:maybe :string]]
   [:private? {:optional true} [:maybe :boolean]]
   [:line {:optional true} [:maybe :int]]])

(def CallEdge
  "A clj-kondo call-graph edge."
  [:map
   [:caller-ns :any] [:caller-fn :any]
   [:callee-ns :any] [:callee-fn :any]
   [:file {:optional true} :any]
   [:row {:optional true} [:maybe :int]]])

(def CallSite
  "A caller or callee projected from a call edge."
  [:map [:ns :string] [:fn :string] [:file :string] [:line [:maybe :int]]])

(def Caller
  "A caller as the impact warning renders it: KG or LSP shaped."
  [:map
   [:ns {:optional true} [:maybe :string]]
   [:fn {:optional true} [:maybe :string]]
   [:name {:optional true} [:maybe :string]]
   [:file {:optional true} [:maybe :string]]
   [:line {:optional true} [:maybe :int]]])

(def VarUsage
  "A clj-kondo var-usage row."
  [:map [:from :any] [:from-var {:optional true} :any] [:to :any] [:name :any]])

(m/=> resolve-fn [:=> [:cat :symbol] [:maybe [:fn {:gen/return #'resolve-fn} var?]]])

(m/=> fresh-file-analysis [:=> [:cat :any] [:maybe :map]])

(m/=> callees-from-usages [:=> [:cat [:maybe [:sequential VarUsage]] :string :string]
                           [:vector [:map [:ns :string] [:fn :string]]]])

(m/=> parse-qualified-name [:=> [:cat :any] [:maybe [:tuple :string :string]]])

(m/=> file-uri->path [:=> [:cat :any] :string])

(m/=> extract-tag [:=> [:cat :string [:maybe [:sequential :any]]] [:maybe :string]])

(m/=> derive-ns-from-file-path [:=> [:cat :string] [:maybe :string]])

(m/=> get-outline [:=> [:cat :any] [:maybe :map]])

(m/=> form->signature [:=> [:cat OutlineForm] :string])

(m/=> form->entry-content [:=> [:cat OutlineForm] :string])

(m/=> form->tags [:function
                  [:=> [:cat :string OutlineForm] [:vector :string]]
                  [:=> [:cat :string OutlineForm :any] [:vector :string]]])

(m/=> inject-scope-tags [:=> [:cat [:sequential :any] :any] [:vector :any]])

(m/=> find-callers-from-call-graph [:=> [:cat [:sequential CallEdge] :any :any] [:vector CallSite]])

(m/=> find-callees-from-call-graph [:=> [:cat [:sequential CallEdge] :any :any] [:vector CallSite]])

(m/=> format-caller-line [:=> [:cat Caller] :string])

(m/=> format-impact-warning [:=> [:cat :string [:sequential Caller]] :string])