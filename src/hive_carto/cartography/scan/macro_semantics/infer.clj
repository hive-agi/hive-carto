;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.macro-semantics.infer
  "L1 Promote (CPPB): turn each kind of macro-grammar evidence into
   Registrations, and fold competing Registrations by origin strength.

   Pure — parsing a source STRING is a calculation, so the dependency-macro
   arglist reader lives here; every byte of IO belongs to the sources layer."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-shape.parse.forms :as shape-forms]
            [hive-shape.parse.semantics :as shape-semantics]
            [hive-carto.cartography.scan.macro-semantics.defaults :as defaults]
            [hive-carto.cartography.scan.macro-semantics.schema :as schema]
            [hive-shape.parse.tokens :as shape-tokens]))

;; =============================================================================
;; Registration primitives
;; =============================================================================

(defn registration
  "Build a Registration for `head` from `grammar` and its evidence."
  ([head grammar origin]
   (registration head grammar origin nil))
  ([head grammar origin detail]
   (when (and (symbol? head) (map? grammar))
     {:head       head
      :grammar    grammar
      :provenance (cond-> {:origin origin}
                    (string? detail) (assoc :detail detail))})))

(defn- rank
  [reg]
  (get schema/origin-rank (get-in reg [:provenance :origin]) -1))

(defn stronger?
  "True when `candidate` outranks `incumbent`. Equal origins keep the incumbent."
  [candidate incumbent]
  (boolean (and candidate (or (nil? incumbent) (> (rank candidate) (rank incumbent))))))

(defn merge-registrations
  "Fold `incoming` over `current`, keeping the stronger origin per head."
  [current incoming]
  (reduce-kv (fn [acc head reg]
               (if (stronger? reg (get acc head)) (assoc acc head reg) acc))
             (or current {})
             (or incoming {})))

(defn- index-by-head
  [registrations]
  (into {} (keep (fn [reg] (when reg [(:head reg) reg]))) registrations))

;; =============================================================================
;; Declared tables (hive defaults + project descriptor)
;; =============================================================================

(defn- ->head
  [x]
  (cond
    (symbol? x) (when (namespace x) x)
    (string? x) (->head (symbol x))
    :else       nil))

(defn declared->registrations
  "Project a {head -> grammar} table into Registrations under `origin`.
   Entries whose head is unqualified or whose grammar is malformed are dropped."
  ([table origin]
   (declared->registrations table origin nil))
  ([table origin detail]
   (index-by-head
    (keep (fn [[head grammar]]
            (when-let [head (->head head)]
              (when (defaults/declared-grammar? grammar)
                (registration head grammar origin detail))))
          (or table {})))))

;; =============================================================================
;; clj-kondo :lint-as
;; =============================================================================

(defn lint-as->registrations
  "Project a clj-kondo `:lint-as` map into Registrations: a head linted AS a
   core def head shares that head's grammar, keeping its OWN name as the form
   type so the address still says which macro wrote the form."
  ([mapping]
   (lint-as->registrations mapping nil))
  ([mapping detail]
   (index-by-head
    (keep (fn [[head target]]
            (let [head   (->head head)
                  target (when (or (symbol? target) (string? target))
                           (name (symbol (str target))))]
              (when-let [base (and head (get defaults/core-head-grammars target))]
                (registration head
                              (assoc base :type (keyword (name head)))
                              :lint-as
                              detail))))
          (or mapping {})))))

;; =============================================================================
;; Dependency macro arglists
;; =============================================================================

(defn naming-parameter?
  "True when a macro parameter name marks its position as the form's NAME."
  [param]
  (boolean (and (string? param)
                (not (str/starts-with? param "&"))
                (re-find defaults/naming-parameter-pattern param))))

(defn introduces-name?
  "True when a head's own spelling says it DEFINES the name it is given.

   hive-shape's structural classifier is the authority: every shape it already
   names (`ns`, `def*`, `deftest`, the cljel def heads) introduces its name, and
   so does any other `def`-prefixed head. Everything else refers to a definition
   made elsewhere."
  [head]
  (let [short (name head)]
    (boolean (or (not= :other (shape-tokens/classify-form-type (symbol short)))
                 (str/starts-with? short "def")))))

(defn arglist->grammar
  "Grammar for `head` when its first parameter names the form, else nil.

   A head that INTRODUCES its name is addressed `:qualified` — the same address
   the structural classifier gives it — so a registration can never weaken a
   shape hive-shape already names. Any other head only REFERS to a definition
   made elsewhere and is addressed as a `:reference`."
  [head args]
  (when (naming-parameter? (first args))
    {:type          (keyword (name head))
     :name-index    1
     :name-style    :symbol
     :address-style (if (introduces-name? head) :qualified :reference)}))

(defn macro-source->grammar
  "Grammar inferred from the SOURCE of a `defmacro`, or nil.

   Every arity is tried; the first whose leading parameter names the form wins."
  [head source]
  (when (and (symbol? head) (string? source) (not (str/blank? source)))
    (let [forms   (:forms (shape-forms/file-outline source))
          arities (mapcat :arities forms)]
      (some (fn [{:keys [args]}] (arglist->grammar head args)) arities))))

(defn- tag-value
  [tags prefix]
  (some (fn [tag]
          (when (and (string? tag) (str/starts-with? tag prefix))
            (subs tag (count prefix))))
        tags))

(defn dependency-macro-entry?
  "True for a carto snippet entry that carries a dependency macro's own source."
  [entry]
  (= "defmacro" (tag-value (:tags entry) "form:")))

(defn dependency-entries->registrations
  "Infer Registrations from the dependency-macro entries a scan already built.

   Input is the scan's {qn -> entry} dependency surface; only entries tagged
   `form:defmacro` are read, and only those whose arglist names a form."
  [entries]
  (index-by-head
   (keep (fn [[qn entry]]
           (when (dependency-macro-entry? entry)
             (when-let [head (->head qn)]
               (when-let [grammar (macro-source->grammar head (:content entry))]
                 (registration head grammar :arglist (tag-value (:tags entry) "file:"))))))
         (or entries {}))))

;; =============================================================================
;; Projection to hive-shape
;; =============================================================================

(defn grammar->semantics
  "Project a MacroGrammar to the hive-shape SyntaxSemantics value the parser
   consults for a head."
  [grammar]
  (shape-semantics/positional grammar))

(m/=> naming-parameter? [:=> [:cat :any] :boolean])

(m/=> stronger? [:=> [:cat [:maybe :map] [:maybe :map]] :boolean])

(m/=> arglist->grammar
      [:=> [:cat :symbol [:maybe [:sequential [:maybe :string]]]]
       [:maybe schema/MacroGrammar]])

(m/=> merge-registrations
      [:=> [:cat [:maybe schema/Registrations] [:maybe schema/Registrations]]
       schema/Registrations])

(m/=> declared->registrations
      [:function
       [:=> [:cat [:maybe :map] schema/Origin] schema/Registrations]
       [:=> [:cat [:maybe :map] schema/Origin [:maybe :string]] schema/Registrations]])

(m/=> lint-as->registrations
      [:function
       [:=> [:cat [:maybe :map]] schema/Registrations]
       [:=> [:cat [:maybe :map] [:maybe :string]] schema/Registrations]])

(m/=> dependency-entries->registrations
      [:=> [:cat [:maybe :map]] schema/Registrations])
