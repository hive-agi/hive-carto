;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.tier-analyzer
  "A foreign LANGUAGE TIER that indexes, plugged into the polyglot scan as an
   `IPolyglotAnalyzer`.

   The engine reads a repository through tree-sitter and knows no types. A
   tier satisfying `lang.ports/ILangIndex` reads its own language through its
   own compiler front end and answers hive-shape's IndexAnswer: rows whose
   addresses already carry the package and the receiver, and edges bound the
   way the compiler binds them. This record is the ADAPTER from that answer
   onto the analyzer port. It holds the answer per handle, projects rows into
   the string-keyed shape the promoter reads through the row-spec, and names
   the module column so the promoter takes the tier's address rather than
   deriving one from the path.

   Generic over the tier: nothing here names a language.

   Rationale: memory 20260904 (Go carto-native, tier-as-analyzer)."
  (:require [hive-carto.cartography.lang.ports :as lang]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [malli.core :as m]
            [clojure.string :as str]))

;; =============================================================================
;; The row shape every indexing tier answers
;; =============================================================================

(def label->kind
  "IndexNode labels -> LangForm kinds. A label outside this map is not a
   definition, and the promoter drops its row."
  {"Function"  :function
   "Method"    :method
   "Struct"    :type
   "Interface" :interface
   "Type"      :type
   "Class"     :class
   "Variable"  :variable
   "Constant"  :constant
   "Module"    :module})

(def row-spec
  "How the promoter reads an indexing tier's rows.

   `:qn` is the tier's `:id`, so an edge endpoint resolves onto the node that
   minted it; `:module` is the address half the promoter keys the store by.
   Column names are the IndexNode keys, spelled as strings, because the rows
   cross this adapter with their keys stringified."
  {:node {:label "label" :name "name" :qn "id" :file "file"
          :line "line" :end-line "end-line" :exported "exported"
          :test "test" :doc "doc" :signature "signature"
          :return-type "return-type" :parent "parent" :module "module"
          :legacy-module "legacy-module"}
   :edge {:from "from" :to "to" :line "line" :confidence "confidence"}
   :label->kind label->kind
   :default-kind nil})

(defn- stringify
  [row]
  (into {} (map (fn [[k v]] [(name k) v])) row))

(defn- edge-row
  "An IndexEdge as the promoter's edge row: string columns, plus the `:rel`
   keyword the adapter is expected to stamp."
  [e]
  (assoc (stringify (dissoc e :rel)) :rel (:rel e)))

(def warning-cap
  "How many of a tier's own indexing errors a scan report carries verbatim.
   The rest are counted, so a module with a thousand type errors still says
   so in one line."
  25)

(defn- warnings
  [{:keys [errors]}]
  (let [n (count errors)]
    (cond-> (vec (take warning-cap errors))
      (> n warning-cap) (conj (str (- n warning-cap) " more indexing error(s) not shown")))))

(defn label-warning
  "nil unless `answer` holds nodes and not one carries a label in
   `label->kind`. Then a warning naming the labels seen: every row of such an
   answer is dropped by the promoter, so the scan would otherwise report
   `:absent` with no reason. Pure."
  [lang answer]
  (let [nodes (:nodes answer)]
    (when (and (seq nodes)
               (not-any? #(contains? label->kind (str (:label %))) nodes))
      (let [seen (sort (distinct (map #(str (:label %)) nodes)))]
        (str (some-> lang name) " tier answered " (count nodes)
             " node(s), none labelled with a definition kind ("
             (str/join ", " (keys label->kind)) "); labels seen: "
             (str/join ", " (take 10 seen))
             (when (> (count seen) 10) ", ...")
             ". Every row is dropped.")))))

(defn handle-for
  "The handle an answer is held under: the language and the root, so two
   roots indexed by one tier never share one."
  [tier project-dir]
  (str (name (lang/language tier)) ":" project-dir))

(defn go-module-prefix
  "Read the Go module declaration at the indexed root. A missing go.mod leaves
   the tier's existing addresses intact; only Go roots with a declared module
   receive a prefix. Package slashes become dots so carto's sole slash remains
   the separator between namespace and declaration."
  [project-dir]
  (let [f (java.io.File. ^String project-dir "go.mod")]
    (when (.isFile f)
      (some (fn [line]
              (let [line (str/trim line)]
                (when (str/starts-with? line "module ")
                  (let [module (first (str/split (str/trim (subs line 7)) #"\s+"))]
                    (when (seq module)
                      (str/replace module "/" "."))))))
            (str/split-lines (slurp f))))))

(defn qualify-go-answer
  "Prefix Go package namespaces before promotion, preserving the provider's
   original node IDs and edge endpoints for the pipeline's resolution table.
   The former namespace travels as :legacy-module so a file-scoped reap can
   retire pre-migration snippets without touching sibling module files.
   Idempotent when a tier has already emitted module-qualified namespaces."
  [prefix answer]
  (if (seq prefix)
    (update answer :nodes
            (fn [nodes]
              (mapv (fn [node]
                      (let [module (:module node)]
                        (if (or (not (seq module))
                                (= module prefix)
                                (str/starts-with? module (str prefix ".")))
                          node
                          (assoc node :module (str prefix "." module)
                                      :legacy-module module))))
                    nodes)))
    answer))

;; =============================================================================
;; The adapter
;; =============================================================================

(defn indexes?
  "True when `tier` claims the index role AND its probe says the machine can
   exercise it now. Never throws: a tier is another library's code."
  [tier]
  (boolean
   (and (satisfies? lang/ILangIndex tier)
        (try (true? (:available? (lang/index-module tier "." {:probe? true})))
             (catch Throwable _ false)))))

(m/=> label-warning [:=> [:cat :any :map] [:maybe :string]])

(defrecord TierAnalyzer [tier answers]
  ports/IPolyglotAnalyzer
  (-provider-id [_] (lang/language tier))

  (-available? [_] (indexes? tier))

  (-row-spec [_] row-spec)

  ;; The whole answer arrives in one call, so this is the only effectful leaf;
  ;; `-nodes` and `-edges` project what it held. The tier's own errors ride
  ;; along as `:warnings` so the scan report can name a package that did not
  ;; type-check, which cost edges rather than nodes.
  (-ensure-index! [_ project-dir _opts]
    (let [a (try (lang/index-module tier project-dir {})
                 (catch Throwable e {:error (ex-message e) :reason :index-threw}))]
      (if (:error a)
        {:error (or (:reason a) :tier/index-failed) :message (str (:error a))}
        (let [h (handle-for tier project-dir)
              a (if (= :go (lang/language tier))
                  (qualify-go-answer (go-module-prefix project-dir) a)
                  a)]
          (swap! answers assoc h a)
          {:handle   h
           :indexed? true
           :nodes    (count (:nodes a))
           :edges    (count (:edges a))
           :warnings (cond-> (warnings a)
                       (label-warning (lang/language tier) a)
                       (conj (label-warning (lang/language tier) a)))}))))

  (-nodes [_ handle]
    (if-let [a (get @answers handle)]
      (mapv stringify (:nodes a))
      {:error :tier/unknown-handle :message (str "no index answer held for " handle)}))

  (-edges [_ handle]
    (if-let [a (get @answers handle)]
      {:rows (mapv edge-row (:edges a)) :skipped []}
      {:error :tier/unknown-handle :message (str "no index answer held for " handle)})))

(defn analyzer
  "The analyzer for one tier. Holds its answers in its own atom, so two
   analyzers over two tiers never see each other's handles."
  [tier]
  (->TierAnalyzer tier (atom {})))

;; =============================================================================
;; Routing helpers
;; =============================================================================

(defn analyzers-for
  "One analyzer per tier in `tiers` that claims some extension in `present`
   AND indexes. The extension test runs first: a tier whose language does
   not occur under the scope is never probed."
  [tiers present]
  (into []
        (comp (filter (fn [t] (some #(lang/claims-extension? t %) present)))
              (filter indexes?)
              (map analyzer))
        tiers))

(defn claimed-extensions
  "The members of `present` some analyzer's tier claims: what the generic
   engine must leave alone."
  [analyzers present]
  (into #{}
        (filter (fn [ext] (some #(lang/claims-extension? (:tier %) ext) analyzers)))
        present))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> handle-for [:=> [:cat :some :string] :string])
(m/=> indexes? [:=> [:cat :any] :boolean])
(m/=> analyzers-for [:=> [:cat [:sequential :any] [:set :string]] [:vector :some]])
(m/=> claimed-extensions [:=> [:cat [:sequential :any] [:set :string]] [:set :string]])
