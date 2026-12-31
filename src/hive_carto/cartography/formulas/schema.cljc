;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.schema
  "Formula-kernel value objects: mechanism/mode enums, blueprint ns-specs,
   formula registry entries, dip-port params, and the BlueprintDelta op sum.
   All registered into the hive-spi registry under :hive.formula/*."
  (:require [hive-carto.cartography.formulas.test-profile :as test-profile]
            [hive-spi.schema.registry :as reg]
            [clojure.string :as str]))

(def ^:private identifier-re
  #"[A-Za-z][A-Za-z0-9_-]*[!?]?")

(def ^:private namespace-re
  #"[A-Za-z][A-Za-z0-9_-]*(?:\.[A-Za-z][A-Za-z0-9_-]*)*")

(def ^:private schema-token-re
  #"[A-Za-z0-9*+!_?<>=.$%&-]+")

(defn legal-clojure-ns?
  "Conservative namespace subset safe for direct source rendering."
  [x]
  (and (string? x)
       (boolean (re-matches namespace-re x))))

(defn project-relative-path?
  "True for non-empty slash-separated project-relative path segments.
   Absolute paths, traversal, backslashes, dots, whitespace, and reader
   delimiters are refused."
  [x]
  (and (string? x)
       (not (str/blank? x))
       (not (str/starts-with? x "/"))
       (not (str/includes? x "\\"))
       (every? #(boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9_-]*" %))
               (str/split x #"/"))))

(defn safe-unqualified-symbol?
  "Conservative source identifier: unqualified symbol with no reader syntax."
  [x]
  (and (symbol? x)
       (nil? (namespace x))
       (boolean (re-matches identifier-re (name x)))))

(defn safe-keyword?
  "Keyword whose namespace/name print as one inert EDN token."
  [x]
  (and (keyword? x)
       (boolean (re-matches schema-token-re (name x)))
       (or (nil? (namespace x))
           (legal-clojure-ns? (namespace x)))))

(defn safe-unqualified-keyword?
  "Unqualified keyword suitable for generated adapter identifiers."
  [x]
  (and (safe-keyword? x)
       (nil? (namespace x))
       (boolean (re-matches identifier-re (name x)))))

(defn safe-qualified-name?
  "Qualified Clojure name rendered into generated source."
  [x]
  (and (string? x)
       (let [[ns-part name-part & more] (str/split x #"/")]
         (and (empty? more)
              (legal-clojure-ns? ns-part)
              (boolean (re-matches identifier-re name-part))))))

(defn safe-schema-form?
  "Pure EDN schema data. Lists, symbols, functions, and objects are refused:
   generated Clojure source evaluates those positions during load or later
   schema execution."
  [x]
  (cond
    (or (nil? x) (boolean? x) (string? x) (number? x)) true
    (keyword? x) (safe-keyword? x)
    (vector? x) (every? safe-schema-form? x)
    (map? x) (every? (fn [[k v]]
                       (and (safe-schema-form? k)
                            (safe-schema-form? v)))
                     x)
    (set? x) (every? safe-schema-form? x)
    :else false))

(defn safe-doc-string?
  "Bounded documentation text with no dangerous C0 control characters.
   Newlines, tabs, and carriage returns remain valid and are escaped by pr-str."
  [x]
  (and (string? x)
       (<= (count x) 4096)
       (not (re-find #"[\x00-\x08\x0B\x0C\x0E-\x1F\x7F]" x))))

(def LegalNamespace
  [:and {:gen/elements ["acme.core" "demo.port" "sample"]}
   :string
   [:fn {:error/message "must be a legal Clojure namespace"}
    legal-clojure-ns?]])

(def ProjectRelativePath
  [:and {:gen/elements ["src" "test" "acme/core"]}
   :string
   [:fn {:error/message "must be a project-relative path without traversal"}
    project-relative-path?]])

(def SafeUnqualifiedSymbol
  [:and {:gen/elements '[value lookup save! ready?]}
   :symbol
   [:fn {:error/message "must be a safe unqualified Clojure symbol"}
    safe-unqualified-symbol?]])

(def SafeUnqualifiedKeyword
  [:and {:gen/elements [:memory :system :redis]}
   :keyword
   [:fn {:error/message "must be a safe unqualified keyword"}
    safe-unqualified-keyword?]])

(def SafeKeyword
  [:and {:gen/elements [:kind :event/kind :sample/value]}
   :keyword
   [:fn {:error/message "must be an inert keyword token"}
    safe-keyword?]])

(def SafeQualifiedName
  [:and {:gen/elements ["acme.core/run" "demo.port/fetch"]}
   :string
   [:fn {:error/message "must be a safe qualified Clojure name"}
    safe-qualified-name?]])

(def SafeSchemaForm
  [:and {:gen/elements [:any :string :int [:map] [:vector :int]
                        [:enum "safe"]]}
   [:fn {:error/message "must be pure EDN schema data; lists are executable"}
    safe-schema-form?]])

(def SafeDocString
  [:and {:gen/elements ["Contract." "Safe documentation."]}
   :string
   [:fn {:error/message "must be bounded documentation without C0 controls"}
    safe-doc-string?]])

(def registered-keys
  "The schema keys this ns contributes to the hive-spi registry."
  (reg/register-all!
   {:hive.formula/mechanism
    [:enum :definterface :defprotocol :defrecord :deftype :defmulti :reify :defn :defadt]

    :hive.formula/mode
    [:enum :greenfield :brownfield]

    :hive.formula/req-spec
    [:map {:closed true}
     [:ns :string]
     [:as {:optional true} :string]
     [:refer {:optional true} [:vector {:gen/max 3} :string]]]

    :hive.formula/form-gen
    [:map {:closed true}
     [:gen :qualified-keyword]
     [:bind {:optional true} [:map-of {:gen/max 3} :keyword :keyword]]
     [:for-each {:optional true} :keyword]
     [:when {:optional true} :keyword]]

    :hive.formula/ns-spec
    [:map {:closed true}
     [:role [:enum :value-objects :port :adapter :pipeline :boundary :test :model]]
     [:slot :keyword]
     [:ns :string]
     [:file :string]
     [:forms [:vector {:gen/max 4} :hive.formula/form-gen]]
     [:for-each {:optional true} :keyword]
     [:when {:optional true} :keyword]
     [:on-exists {:optional true} [:enum :noop :insert]]
     [:stub-policy {:optional true} [:enum :all-skip :all-real]]
     [:move {:optional true}
      [:map {:closed true}
       [:qns :keyword]
       [:via [:= :extract-namespace]]]]]

    :hive.formula/blueprint
    [:map {:closed true}
     [:nses [:vector {:gen/max 4} :hive.formula/ns-spec]]]

    :hive.formula/test-profile
    test-profile/TestProfile

    :hive.formula/facet-coverage
    test-profile/FacetCoverage

    :hive.formula/certify
    [:map {:closed true}
     [:required-tier :keyword]
     [:post-tier :keyword]
     [:per-role-cap {:optional true} [:map-of {:gen/max 3} :keyword :keyword]]
     [:required-facets {:optional true} [:set {:gen/max 3} :keyword]]
     [:test-profile {:optional true} :hive.formula/test-profile]
     [:csimp {:optional true} [:maybe :map]]
     [:on-shortfall [:enum :rollback :needs-review]]]

    :hive.formula/entry
    [:map {:closed true}
     [:formula/id :keyword]
     [:formula/version pos-int?]
     [:action-plan? {:optional true} [:= true]]
     [:name :string]
     [:description :string]
     [:mechanism :hive.formula/mechanism]
     [:lens [:set {:gen/max 3} :qualified-keyword]]
     [:modes [:set :hive.formula/mode]]
     [:params-schema :qualified-keyword]
     [:select {:optional true} :map]
     [:blueprint :hive.formula/blueprint]
     [:edges-fn :qualified-keyword]
     [:rewrite-fn {:optional true} :qualified-keyword]
     [:obligations [:set {:gen/max 3} :qualified-keyword]]
     [:certify :hive.formula/certify]
     [:greenfield {:optional true}
      [:map {:closed true}
       [:required-params [:vector :keyword]]
       [:skip [:set :keyword]]]]]

    :hive.formula/dip-port-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:base-path ProjectRelativePath]
     [:src-dir {:optional true} ProjectRelativePath]
     [:test-dir {:optional true} ProjectRelativePath]
     [:port-name SafeUnqualifiedSymbol]
     [:methods
      [:vector
       [:map {:closed true}
        [:name SafeUnqualifiedSymbol]
        [:args [:vector SafeUnqualifiedSymbol]]
        [:in-schema SafeSchemaForm]
        [:out-schema SafeSchemaForm]
        [:doc {:optional true} SafeDocString]]]]
     [:adapters
      [:vector
       [:map {:closed true}
        [:key SafeUnqualifiedKeyword]
        [:fields {:optional true} [:vector SafeUnqualifiedSymbol]]]]]
     [:value-objects [:map-of [:and :qualified-keyword SafeKeyword] SafeSchemaForm]]
     [:stateful? {:optional true} :boolean]
     [:invariants {:optional true}
      [:vector [:map [:name :string] [:pred-src :string]]]]
     [:move-qns {:optional true} [:vector :string]]]

    :hive.formula/multi-dispatch-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:base-path ProjectRelativePath]
     [:src-dir {:optional true} ProjectRelativePath]
     [:test-dir {:optional true} ProjectRelativePath]
     [:multi-name SafeUnqualifiedSymbol]
     [:dispatch-key SafeKeyword]
     [:in-schema SafeSchemaForm]
     [:out-schema SafeSchemaForm]
     [:variants
      [:vector
       [:map {:closed true}
        [:key SafeKeyword]
        [:doc {:optional true} SafeDocString]]]]
     [:value-objects [:map-of [:and :qualified-keyword SafeKeyword] SafeSchemaForm]]
     [:rewrites {:optional true}
      [:vector
       [:map {:closed true}
        [:qn SafeQualifiedName]
        [:subject-arg {:optional true} SafeUnqualifiedSymbol]]]]]

    :hive.formula/facts
    [:map {:closed true}
     [:nses [:set :string]]
     [:forms
      [:map-of :string
       [:map {:closed true}
        [:file :string]
        [:source :string]
        [:args {:optional true} [:vector :symbol]]
        [:requires {:optional true} [:vector :hive.formula/req-spec]]]]]]

    :hive.formula/at
    [:map {:closed true}
     [:line [:int {:min 1}]]
     [:col [:int {:min 1}]]]

    :hive.formula/op.create-ns
    [:map {:closed true}
     [:op [:= :create-ns]]
     [:slot :keyword]
     [:role :keyword]
     [:ns :string]
     [:file :string]
     [:source :string]
     [:requires [:vector :hive.formula/req-spec]]]

    :hive.formula/op.insert-form
    [:map {:closed true}
     [:op [:= :insert-form]]
     [:slot :keyword]
     [:role :keyword]
     [:ns :string]
     [:file :string]
     [:source :string]
     [:requires [:vector :hive.formula/req-spec]]]

    :hive.formula/op.add-require
    [:map {:closed true}
     [:op [:= :add-require]]
     [:file :string]
     [:ns :string]
     [:as {:optional true} :string]]

    :hive.formula/op.noop
    [:map {:closed true}
     [:op [:= :noop]]
     [:slot :keyword]
     [:reason :keyword]]

    :hive.formula/op.move-forms
    [:map {:closed true}
     [:op [:= :move-forms]]
     [:slot :keyword]
     [:qns [:vector :string]]
     [:target-ns :string]
     [:target-file :string]
     [:moves
      [:vector
       [:map {:closed true}
        [:qn :string]
        [:file :string]
        [:source :string]]]]]

    :hive.formula/op.rewrite-form
    [:map {:closed true}
     [:op [:= :rewrite-form]]
     [:qn :string]
     [:file :string]
     [:source :string]
     [:at {:optional true} :hive.formula/at]]

    :hive.formula/op.delete-form
    [:map {:closed true}
     [:op [:= :delete-form]]
     [:qn :string]
     [:file :string]
     [:at {:optional true} :hive.formula/at]]

    :hive.formula/delta-op
    [:multi {:dispatch :op}
     [:create-ns :hive.formula/op.create-ns]
     [:insert-form :hive.formula/op.insert-form]
     [:add-require :hive.formula/op.add-require]
     [:noop :hive.formula/op.noop]
     [:move-forms :hive.formula/op.move-forms]
     [:rewrite-form :hive.formula/op.rewrite-form]
     [:delete-form :hive.formula/op.delete-form]]

    :hive.formula/greenfield-op
    [:multi {:dispatch :op}
     [:create-ns :hive.formula/op.create-ns]
     [:insert-form :hive.formula/op.insert-form]
     [:add-require :hive.formula/op.add-require]
     [:noop :hive.formula/op.noop]]

    :hive.formula/delta
    [:map {:closed true}
     [:formula :keyword]
     [:mode :hive.formula/mode]
     [:bindings :map]
     [:ops [:vector :hive.formula/delta-op]]
     [:allowed-new-edges
      [:vector
       [:map {:closed true}
        [:from :string]
        [:to :string]]]]
     [:obligation-audit
      [:map {:closed true}
       [:allowed [:set :qualified-keyword]]
       [:rejected [:set :qualified-keyword]]]]
     [:harvest {:optional true}
      [:map {:closed true}
       [:harvest-variant-keys [:vector :keyword]]
       [:harvest-default? :boolean]
       [:default-carried? :boolean]
       ;; The ladder's own branch source per key, its default branch and its
       ;; subject arg: what preserves-total-domain compares emitted method
       ;; bodies against. Optional so a coverage-only delta still conforms;
       ;; the law refuses emitted methods it has no bodies to measure against.
       [:ladder-bodies {:optional true} [:map-of :any :string]]
       [:ladder-default {:optional true} :string]
       [:harvest-arg {:optional true} :string]]]
     [:warnings {:optional true} [:vector :map]]]}))

(def multi-default-keys
  "Params of the `:multi-default` formula: the totality guard inserted into an
   EXISTING defmulti's namespace. The default method's arg vector is
   SYNTHESIZED from :arity/:variadic? rather than copied from a sibling — a
   harvested arg vector may be a destructuring form, which is not safe to
   re-emit."
  (reg/register-all!
   {:hive.formula/multi-default-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:base-path ProjectRelativePath]
     [:src-dir {:optional true} ProjectRelativePath]
     [:test-dir {:optional true} ProjectRelativePath]
     [:multi-name SafeUnqualifiedSymbol]
     [:arity [:int {:min 0 :max 20}]]
     [:variadic? {:optional true} :boolean]
     [:err-key [:and :qualified-keyword SafeKeyword]]]}))

(def adt-field-types
  "Closed vocabulary of field types an `:adt-sum` variant may declare. Each
   names a `clojure.core` predicate `<name>?` that `defadt` accepts as a field
   predicate, so the emitted schema map never carries caller-supplied code: a
   field type is picked from this set, never written as a symbol."
  [:any :boolean :double :int :keyword :map :nat-int :number :pos-int
   :sequential :set :string :symbol :vector])

(def adt-sum-keys
  "Params of the `:adt-sum` formula: close a `:type`-discriminated bag of maps
   into a hive-dsl `defadt` sum and, brownfield, rewrite the `case` ladder that
   switches on the discriminator into an exhaustive `adt-case`.

   Plus the closed `:adt-sum` smell variant. It mirrors `:case-ladder` field for
   field, but it is a DIFFERENT kind on purpose: a ladder with a default branch
   is an OPEN dispatch (multi-dispatch's), and only a ladder with none is a
   closed sum. The kind is how the rule chain tells the two apart without
   reordering."
  (reg/register-all!
   {:hive.formula/adt-sum-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:base-path ProjectRelativePath]
     [:src-dir {:optional true} ProjectRelativePath]
     [:test-dir {:optional true} ProjectRelativePath]
     [:adt-name SafeUnqualifiedSymbol]
     [:discriminator SafeKeyword]
     [:variants
      [:vector {:min 1}
       [:map {:closed true}
        [:key SafeKeyword]
        [:fields {:optional true}
         [:map-of {:gen/max 3} SafeUnqualifiedKeyword (into [:enum] adt-field-types)]]]]]
     [:rewrites {:optional true}
      [:vector
       [:map {:closed true}
        [:qn SafeQualifiedName]
        [:subject-arg {:optional true} SafeUnqualifiedSymbol]]]]]

    :hive.formula/smell.adt-sum
    [:map {:closed true}
     [:kind [:= :adt-sum]]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:dispatch-key {:optional true} :keyword]
     [:subject {:optional true} :symbol]
     [:variant-keys {:optional true} [:vector :keyword]]
     [:has-default? {:optional true} :boolean]
     [:branch-count {:optional true} :int]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]}))

(def effect-boundary-keys
  "Params of the `:effect-boundary` formula: hoist an existing defn's body into
   a generated `.boundary` namespace and leave the original delegating to it.
   The generated fn's arg vector and body are HARVESTED from the rewrite
   target, so neither is a param; only the boundary fn's NAME is declared."
  (reg/register-all!
   {:hive.formula/effect-boundary-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:base-path ProjectRelativePath]
     [:src-dir {:optional true} ProjectRelativePath]
     [:test-dir {:optional true} ProjectRelativePath]
     [:fn-name SafeUnqualifiedSymbol]
     [:rewrites {:optional true}
      [:vector [:map {:closed true} [:qn SafeQualifiedName]]]]]}))

(def narrow-visibility-keys
  "Params of the `:narrow-visibility` formula: flip a public def whose every
   caller lives in its own namespace to private. The formula generates NO
   namespace — its whole product is the rewrite — so `:rewrites` is required."
  (reg/register-all!
   {:hive.formula/narrow-visibility-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:rewrites [:vector [:map {:closed true} [:qn SafeQualifiedName]]]]]}))

(def repair-schema-arity-keys
  "Params of the `:repair-schema-arity` formula: grow a drifted malli function
   schema to the subject defn's real arity by appending `:any` placeholders.
   The formula generates NO namespace — its whole product is the rewrite — and
   the rewrite is POSITION-addressed, because an `(m/=> subj …)` satellite has
   no qn of its own; `:qn` is the subject it is attached to."
  (reg/register-all!
   {:hive.formula/repair-schema-arity-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:rewrites
      [:vector
       [:map {:closed true}
        [:qn SafeQualifiedName]
        [:schema-text :string]
        [:schema-line [:int {:min 1}]]
        [:schema-col [:int {:min 1}]]
        [:schema-arity [:int {:min 0}]]
        [:defn-arity [:int {:min 0}]]]]]]}))

(def implement-protocol-methods-keys
  "Params of the `:implement-protocol-methods` formula: splice a throwing stub
   for every unimplemented protocol method into an existing impl form. The
   formula generates NO namespace — its whole product is the rewrite — and the
   rewrite is whole-form, because the impl form does have a qn of its own.
   Only single-subject impl shapes are expressible; `extend-protocol` names
   several types in one form, so an appended method has no unambiguous owner."
  (reg/register-all!
   {:hive.formula/implement-protocol-methods-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:rewrites
      [:vector
       [:map {:closed true}
        [:qn SafeQualifiedName]
        [:protocol-qn SafeQualifiedName]
        [:impl-form-type [:enum "deftype" "defrecord" "extend-type"]]
        [:missing-signatures [:map-of :string [:vector :string]]]]]]]}))

(def remove-dead-form-keys
  "Params of the `:remove-dead-form` formula: delete a PRIVATE def that no
   observed caller reaches. The formula generates nothing and its single op is
   the only destructive one in the vocabulary, so `:form-type` rides in the
   bindings — the strategy re-reads the target's head and refuses when the
   index disagrees with the file."
  (reg/register-all!
   {:hive.formula/remove-dead-form-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:rewrites
      [:vector
       [:map {:closed true}
        [:qn SafeQualifiedName]
        [:form-type :string]]]]]}))

(def remove-orphaned-schema-keys
  "Params of the `:remove-orphaned-schema` formula: delete a function-schema
   satellite whose subject resolves to nothing. Generates nothing, addresses
   the satellite by POSITION, and — unlike every other brownfield formula —
   cannot hydrate: the subject has no def to fetch a source from, which is the
   very condition being repaired. The schema's own text therefore IS the
   target's source, and the strategy re-reads it to confirm the head and
   subject before emitting the delete."
  (reg/register-all!
   {:hive.formula/remove-orphaned-schema-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:rewrites
      [:vector
       [:map {:closed true}
        [:qn SafeQualifiedName]
        [:subject :string]
        [:schema-head [:enum "=>" "fdef"]]
        [:schema-line [:int {:min 1}]]
        [:schema-col [:int {:min 1}]]]]]]}))

(def inline-into-caller-keys
  "Params of the `:inline-into-caller` formula: fold a single-caller private fn
   into its one caller and delete it. The rewrite TARGET is the CALLER — the
   form whose body changes — while the callee rides in the rewrite entry, which
   is why this is the first formula whose smell declares `:related-qns`."
  (reg/register-all!
   {:hive.formula/inline-into-caller-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:rewrites
      [:vector
       [:map {:closed true}
        [:qn SafeQualifiedName]
        [:callee-qn SafeQualifiedName]
        [:callee-name :string]
        [:callee-file :string]
        [:callee-source :string]]]]]}))

(def relocate-to-caller-ns-keys
  "Params of the `:relocate-to-caller-ns` formula: move a form to the namespace
   every one of its non-test callers already lives in, and un-alias the call
   sites that reached it through the old namespace.

   `:rewrites` is heterogeneous because the planner drives ONE strategy call
   per entry and this repair has two kinds of work: the `:move` entry names the
   form leaving its namespace, each `:caller` entry names a form whose body
   still says `alias/f`. `:source-ns` is the namespace being LEFT — the one the
   alias in each caller's require points at."
  (reg/register-all!
   {:hive.formula/relocate-to-caller-ns-params
    [:map {:closed true}
     [:base-ns LegalNamespace]
     [:source-ns LegalNamespace]
     [:target-ns LegalNamespace]
     [:fn-name :string]
     [:rewrites
      [:vector
       [:multi {:dispatch :role}
        [:move
         [:map {:closed true}
          [:role [:= :move]]
          [:qn SafeQualifiedName]
          [:target-ns LegalNamespace]
          [:target-file :string]]]
        [:caller
         [:map {:closed true}
          [:role [:= :caller]]
          [:qn SafeQualifiedName]
          [:source-ns LegalNamespace]
          [:fn-name :string]]]]]]]}))

(def rule-keys
  "W5 smell->formula OCP rule-chain value objects. Additive to the registry.
   :smell     — the BASE contract every detector candidate satisfies (open:
                each smell CLASS adds its own fields).
   :smell.*   — one closed variant per smell class, dispatched by :kind.
   :rule      — one ordered chain row: preds gate it, it names formula+bind-fn.
   :bind-out  — a bind-fn's product: the plan/plan inputs (bindings+facts+mode).
   :selection — the chain's verdict for one smell."
  (reg/register-all!
   {:hive.formula/smell
    [:map
     [:kind :keyword]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]]

    :hive.formula/smell.case-ladder
    [:map {:closed true}
     [:kind [:= :case-ladder]]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:dispatch-key {:optional true} :keyword]
     [:subject {:optional true} :symbol]
     [:variant-keys {:optional true} [:vector :keyword]]
     [:has-default? {:optional true} :boolean]
     [:branch-count {:optional true} :int]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]

    :hive.formula/smell.multi-totality
    [:map {:closed true}
     [:kind [:= :multi-totality]]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:multi-name :string]
     [:arity [:int {:min 0 :max 20}]]
     [:variadic? {:optional true} :boolean]
     [:method-count :int]
     [:dispatch-vals {:optional true} [:vector :string]]]

    :hive.formula/smell.purity-taint
    [:map {:closed true}
     [:kind [:= :purity-taint]]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:effect-set [:set :keyword]]
     [:direct? :boolean]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]

    :hive.formula/smell.api-bloat
    [:map {:closed true}
     [:kind [:= :api-bloat]]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:form-type [:enum "defn" "def"]]
     [:docstring? :boolean]
     [:caller-count {:optional true} [:int {:min 0}]]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]

    :hive.formula/smell.move-cand
    [:map {:closed true}
     [:kind [:= :move-cand]]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:target-ns :string]
     [:target-qn :string]
     [:caller-qns [:vector :string]]
     [:own-ns-caller-count [:int {:min 0}]]
     [:other-external-count [:int {:min 0}]]
     [:single-target? :boolean]
     [:related-qns [:vector :string]]
     [:related {:optional true}
      [:map-of :string
       [:map {:closed true}
        [:file {:optional true} :string]
        [:source {:optional true} :string]
        [:args {:optional true} [:vector :symbol]]
        [:requires {:optional true} [:vector :hive.formula/req-spec]]]]]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]

    :hive.formula/smell.inline-cand
    [:map {:closed true}
     [:kind [:= :inline-cand]]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:caller-qn :string]
     [:caller-count [:int {:min 1}]]
     [:loc {:optional true} [:int {:min 0}]]
     [:related-qns [:vector :string]]
     [:related {:optional true}
      [:map-of :string
       [:map {:closed true}
        [:file {:optional true} :string]
        [:source {:optional true} :string]
        [:args {:optional true} [:vector :symbol]]
        [:requires {:optional true} [:vector :hive.formula/req-spec]]]]]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]

    :hive.formula/smell.orphaned-schema
    [:map {:closed true}
     [:kind [:= :orphaned-schema]]
     [:qn :string]
     [:file :string]
     [:line [:int {:min 1}]]
     [:subject :string]
     [:schema-head [:enum "=>" "fdef"]]
     [:schema-col [:int {:min 1}]]
     [:schema-text :string]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]

    :hive.formula/smell.dead-code
    [:map {:closed true}
     [:kind [:= :dead-code]]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:form-type :string]
     [:visibility [:enum "public" "private"]]
     [:caller-count [:int {:min 0}]]
     [:multimethod-upstream? :boolean]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]

    :hive.formula/smell.protocol-impl-gap
    [:map {:closed true}
     [:kind [:= :protocol-impl-gap]]
     [:qn :string]
     [:file :string]
     [:line {:optional true} :int]
     [:protocol-qn :string]
     [:impl-form-type [:enum "deftype" "defrecord" "extend-type" "extend-protocol"]]
     [:missing-signatures [:map-of :string [:vector :string]]]
     [:method-count [:int {:min 0}]]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]

    :hive.formula/smell.schema-drift
    [:map {:closed true}
     [:kind [:= :schema-drift]]
     [:qn :string]
     [:file :string]
     [:line [:int {:min 1}]]
     [:subject :string]
     [:schema-head [:enum "=>" "fdef"]]
     [:schema-col [:int {:min 1}]]
     [:schema-text :string]
     [:schema-arity [:int {:min 0}]]
     [:defn-arity [:int {:min 0}]]
     [:args {:optional true} [:vector :symbol]]
     [:source {:optional true} :string]
     [:requires {:optional true} [:vector :hive.formula/req-spec]]]

    :hive.formula/rule
    [:map {:closed true}
     [:rule/id :keyword]
     [:when [:vector :keyword]]
     [:formula :keyword]
     [:bind-fn :keyword]
     [:confidence [:double {:min 0.0 :max 1.0}]]]

    :hive.formula/bind-out
    [:map {:closed true}
     [:bindings :map]
     [:facts :hive.formula/facts]
     [:mode :hive.formula/mode]]

    :hive.formula/selection
    [:map {:closed true}
     [:status [:enum :auto-select :needs-review :no-match]]
     [:rule/id {:optional true} :keyword]
     [:formula {:optional true} :keyword]
     [:confidence {:optional true} [:double {:min 0.0 :max 1.0}]]
     [:mode {:optional true} :hive.formula/mode]
     [:bindings {:optional true} :map]
     [:facts {:optional true} :hive.formula/facts]
     [:reason {:optional true} :qualified-keyword]]}))

(def result-of
  "Result shape for m/=> contracts (registry-free)."
  [:or [:map [:ok :any]] [:map [:error :qualified-keyword]]])
