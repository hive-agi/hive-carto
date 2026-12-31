;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.kondo-data
  "clj-kondo-direct analysis provider for file-subset scans.

   Produces the same {:var-defs :call-graph :ns-graph} contract as
   `contracts/resolve-lsp-data`, but from a clj-kondo run over ONLY the named
   files — no whole-project dump. Rows carry :col, so downstream location
   enrichment short-circuits. See kanban CARTO-KONDO-LSP-DATA."
  (:require [hive-carto.carto-editing.bridges :as bridges]
            [clojure.string :as str]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-shape.fs.source-exts :as ext]))

(def ^:private analysis-config
  "clj-kondo config: :arglists activates :arglist-strs on var-definitions."
  {:analysis {:arglists true :var-usages true :java-class-usages true}})

(defn- vd->var-def
  "One kondo var-definition -> the resolve-lsp-data :var-defs row shape."
  [vd]
  {:ns         (:ns vd)
   :name       (:name vd)
   :file       (str "file://" (:filename vd))
   :row        (:row vd)
   :col        (:col vd)
   :end-row    (:end-row vd)
   :arglists   (or (:arglist-strs vd) [])
   :private?   (boolean (:private vd))
   :macro?     (boolean (:macro vd))
   :defined-by (:defined-by vd)})

(defn- vu->call-edge
  "One kondo var-usage -> the resolve-lsp-data :call-graph row shape.
   :col is carried — kondo knows the exact call site."
  [vu]
  {:caller-ns (:from vu)
   :caller-fn (:from-var vu)
   :callee-ns (:to vu)
   :callee-fn (:name vu)
   :file      (str "file://" (:filename vu))
   :row       (:row vu)
   :col       (:col vu)})

(defn- java-usage->call-edge
  "A called Java method becomes the same call-graph row shape as a var usage.
   Imports and bare class references have no :call true and must not mint edges."
  [usage caller-ns caller-fn]
  (when (and (true? (:call usage)) (:class usage) (:method-name usage))
    {:caller-ns caller-ns
     :caller-fn caller-fn
     :callee-ns (symbol (str (:class usage)))
     :callee-fn (symbol (str (:method-name usage)))
     :file      (str "file://" (:filename usage))
     :row       (:row usage)
     :col       (:col usage)}))

(def ^:private container-macros
  "Def macros whose BODY carries calls clj-kondo attributes to no var."
  '#{clojure.core/defrecord cljs.core/defrecord
     clojure.core/deftype   cljs.core/deftype})

(defn- container-spans
  "Var-definitions made by `container-macros`, grouped by :filename.
   Each entry is {:name :filename :row :end-row :span :generated?}. Pure."
  [var-definitions]
  (->> var-definitions
       (filter #(and (:row %) (:end-row %) (:name %) (:filename %)
                     (contains? container-macros (:defined-by %))))
       (map (fn [d]
              {:name       (:name d)
               :filename   (:filename d)
               :row        (long (:row d))
               :end-row    (long (:end-row d))
               :span       (- (long (:end-row d)) (long (:row d)))
               :generated? (boolean (re-find #"^(->|map->)" (str (:name d))))}))
       (group-by :filename)))

(defn- enclosing-container
  "Name of the innermost container in SPANS-BY-FILE whose body encloses VU,
   or nil when no container does. Matching is per-file and excludes the head
   row, so a defining macro never becomes a callee; ties resolve to the type's
   own name ahead of its generated ->X / map->X constructors. Pure."
  [spans-by-file vu]
  (when-let [row (:row vu)]
    (:name (->> (get spans-by-file (:filename vu))
                (filter #(and (< (:row %) (long row))
                              (<= (long row) (:end-row %))))
                (sort-by (juxt :span :generated?))
                first))))

(defn outline-form-spans
  "Per-file [row,end-row] spans of the TOP-LEVEL FORMS carto's own outline sees,
   as {filename [{:form :row :end-row :span}]}. Pure given `outline-fn`.

   This is the general answer to \"whose body is this call in?\". clj-kondo
   reports :from-var only for a usage inside a form that DEFINES A VAR, so a
   call inside a defmethod, an extend-type, a reify, or any project macro's
   body carries none — and for a defmethod kondo emits no var-definition at
   all, so no span built from var-definitions can ever enclose it. The outline
   has no such blind spot: it enumerates every top-level form and already
   addresses each one canonically.

   `outline-fn` is (fn [{:file path}] -> {:forms [...]}) — injected, so this ns
   stays free of the structural port. A file the outline cannot read simply
   contributes no spans; attribution then falls back and, failing that, the
   usage is dropped exactly as before."
  [outline-fn files]
  (if-not outline-fn
    {}
    (into {}
          (keep (fn [f]
                  (when-let [forms (:forms (outline-fn {:file f}))]
                    (let [spans (->> forms
                                     (filter (fn [fm]
                                               (and (:line fm) (:end-line fm)
                                                    (not (str/blank? (str (:name fm)))))))
                                     (map (fn [fm]
                                            {:form    fm
                                             :row     (long (:line fm))
                                             :end-row (long (:end-line fm))
                                             :span    (- (long (:end-line fm))
                                                         (long (:line fm)))}))
                                     vec)]
                      (when (seq spans) [f spans])))))
          files)))

(defn- enclosing-form
  "Innermost outline form in SPANS-BY-FILE whose BODY encloses VU, or nil.
   Per-file, head row excluded so a defining macro never becomes a callee,
   innermost by span."
  [spans-by-file vu]
  (when-let [row (:row vu)]
    (:form (->> (get spans-by-file (:filename vu))
                (filter #(and (< (:row %) (long row))
                              (<= (long row) (:end-row %))))
                (sort-by :span)
                first))))

(defn- form-caller-fn
  "Name half of FORM's canonical carto address under CALLER-NS, or nil.

   The address comes from `digest/form->qn`, the same fn the scan collectors
   use, so the discriminated spelling of a defmethod (`f::dispatch`) has ONE
   definition. Spelling it a second time here is how a caller-fn would come to
   name a snippet the index does not hold."
  [form caller-ns]
  (when-not (str/blank? (str caller-ns))
    (let [qn (str (digest/form->qn (str caller-ns) form))]
      (when-let [i (str/index-of qn "/")]
        (let [nm (subs qn (inc i))]
          (when-not (str/blank? nm) nm))))))

(defn analysis->lsp-data
  "Project a raw clj-kondo analysis map into the resolve-lsp-data contract.

   Attribution of a var-usage to its CALLER, in order:
     1. `:from-var` — kondo knew, which it does for any var-defining form.
     2. the innermost OUTLINE form whose body encloses it (`:form-spans`) —
        the general case, and the only one that reaches a defmethod body,
        for which kondo emits no var-definition to enclose it.
     3. the innermost defrecord/deftype whose body encloses it — kept for a
        caller that supplies no outline spans.
   A usage nothing encloses is excluded, matching the LSP extractor.

   Java method calls use the same outline/container attribution, with the
   defining namespace recovered per file when kondo omits :from. Imports and
   class references are excluded by :call true and :method-name.

   Pure. `opts` is {:form-spans {filename [span...]}} from
   `outline-form-spans`; the 1-arity supplies none and behaves exactly as
   before."
  ([analysis] (analysis->lsp-data analysis nil))
  ([{:keys [var-definitions var-usages java-class-usages namespace-definitions]}
    {:keys [form-spans]}]
   (let [vds   (or var-definitions [])
         spans (container-spans vds)
         namespaces (into {} (concat (map (juxt :filename :ns) vds)
                                     (map (juxt :filename :name) namespace-definitions)))
         caller (fn [usage ns-name]
                  (or (:from-var usage)
                      (some-> (enclosing-form form-spans usage)
                              (form-caller-fn ns-name))
                      (enclosing-container spans usage)))]
     {:var-defs   (mapv vd->var-def vds)
      :call-graph (into
                   (into [] (keep (fn [vu]
                                    (when-let [name (caller vu (:from vu))]
                                      (vu->call-edge (assoc vu :from-var name)))))
                         (or var-usages []))
                   (keep (fn [usage]
                           (let [ns-name (or (:from usage)
                                             (get namespaces (:filename usage)))]
                             (when (and ns-name (true? (:call usage))
                                        (:method-name usage))
                               (when-let [name (caller usage ns-name)]
                                 (java-usage->call-edge usage ns-name name))))))
                   (or java-class-usages []))
      :ns-graph   []})))

(defn clj-file?
  "True for a path whose extension the analyzer surfaces var-defs for.

   Reads `source-exts/lsp-source-exts` — the dialect registry's own projection
   — rather than a second hand-written extension list: clj-kondo's directory
   crawl walks .cljd as well as .clj/.cljc/.cljs, and a literal
   `#\"\\.clj[cs]?$\"` here dropped its rows."
  [path]
  (boolean (and (string? path)
                (ext/lsp-source-ext? path))))

(defn resolve-for-files
  "Analysis provider over a file subset: clj-kondo on the .clj/.cljc/.cljs
   members of :files, projected to the resolve-lsp-data contract.

   Outline spans are computed alongside the kondo run so a call inside a
   defmethod (or any other non-var-defining macro body) is attributed to the
   form it actually sits in rather than dropped. The outline is resolved
   lazily through the structural port and is best-effort: without it the
   projection degrades to the defrecord/deftype fallback, never fails.

   No clj members -> empty data (kondo never runs). kondo missing from the
   classpath or throwing -> {:error kw :message str}; the caller owns any
   fallback."
  [{:keys [files outline-fn]}]
  (let [clj-files (into []
                        (comp (filter clj-file?)
                              (filter #(.exists (java.io.File. ^String %))))
                        files)]
    (if (empty? clj-files)
      {:var-defs [] :call-graph [] :ns-graph []}
      (if-let [kondo-run! (bridges/try-resolve 'clj-kondo.core/run!)]
        (try
          (let [{:keys [analysis]} (kondo-run! {:lint      clj-files
                                                :config    analysis-config
                                                :skip-lint true})
                ;; Default: through the scan-lifetime outline cache, so inside
                ;; a full scan the parser pool later TAKES this outline instead
                ;; of outlining the file a second time (scan.outline-cache, H3).
                ;; :outline-fn overrides it (a caller outside the scan's
                ;; process model, e.g. the bench's sidecar stand-in).
                outline-fn (or outline-fn
                               (bridges/try-resolve 'hive-carto.cartography.scan.outline-cache/outline))
                spans      (try (outline-form-spans outline-fn clj-files)
                                (catch Exception _ {}))]
            (analysis->lsp-data analysis {:form-spans spans}))
          (catch Exception e
            {:error   :analysis/kondo-failed
             :message (str "clj-kondo file-subset analysis failed: "
                           (ex-message e))}))
        {:error   :analysis/kondo-unavailable
         :message "clj-kondo.core not on classpath"}))))