;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.action
  "Action Algebra — L1 data: software-engineering *intents* as values.

   The keystone of the homoiconic action algebra (north-star an earlier design decision). Where `carto-editing.patch/CartoPatch` is
   the SYNTACTIC layer (delete-form, replace-form, add-require — mechanical
   ops with no meaning), `Action` is the SEMANTIC layer: each variant names
   a refactoring *intent* the way an engineer would say it out loud.

   Two-layer stratification (Stratification-as-Design, mem
   `20260415135102-1d300fdc`):

     intent  →  Action          (this ns — what we mean)
                  │ compile
                  ▼
     syntax  →  CartoPatch       (patch.clj — what we do to the text)

   An Action is INERT DATA: printable, EDN-serialisable, queryable,
   storable. It does NOT touch the filesystem. Lowering an Action to a
   CartoPatch happens in `action-algebra.core`; checking it against the
   stratification laws happens in `action-algebra.law`. This ns only
   defines the vocabulary and which laws each verb is obligated to honour.

   Why a closed ADT and not open maps: the variant set IS the algebra's
   surface. Closing it at macro-expansion time means `adt-case` is
   exhaustive — adding a verb without teaching the compiler + the law
   table to handle it is a compile error, not a silent no-op (the failure
   mode `let-ok` was hardened against, mem note 2026-05-02)."
  (:require [hive-dsl.adt :refer [defadt adt-case]]
            [malli.core :as m]))

;; =============================================================================
;; The Action ADT — the verbs of the algebra
;; =============================================================================

(defadt Action
  "Closed sum of semantic refactoring intents. Each variant carries the
   minimal data needed to (a) check it against the laws and (b) lower it
   to a CartoPatch. `qn` is the canonical address (\"ns/name\"), matching
   carto's `qn` convention (mem `20260423144009`)."

  ;; THE keystone vertical: pull effectful calls out of a form that is
  ;; meant to be pure, hoisting them to an outer (boundary) namespace.
  ;; Satisfies effect-flows-outward by construction; the law check proves
  ;; the destination really is more-outer than the source.
  [:action/extract-effect-to-boundary
   {:qn string? :effects set? :boundary-ns string? :boundary-fn (some-fn nil? string?)}]

  ;; Assert+refactor a form to purity (strip its effect calls). The
  ;; behaviour-preservation law is intentionally RELAXED for this verb —
  ;; making something pure changes behaviour at the seam by design.
  [:action/make-pure
   {:qn string?}]

  ;; Relocate a form to another file/ns. Must not move an effectful form
  ;; into a more-inner stratum (deps/effect-flows-inward guard).
  [:action/move-form
   {:qn string? :to-file string?}]

  ;; Rename across the form's scope. Behaviour-preserving; touches every
  ;; caller (drives the conformal delta's stale set).
  [:action/rename-symbol
   {:qn string? :new-name string?}]

  ;; Inline a form at its call sites then delete the definition.
  ;; Behaviour-preserving; widens the impact set to all callers.
  [:action/inline-form
   {:qn string?}]

  ;; Convert a Result railway (`r/let-ok`) orchestration into an FSM pipeline.
  [:action/let-ok->fsm-pipeline
   {:qn string?}]

  ;; Extract selected railway bindings into a named stage function.
  [:action/extract-stage
   {:qn string? :stage-name string?}]

  ;; Collapse repeated binding of one symbol into a helper call.
  [:action/split-rebound-symbol
   {:qn string? :symbol string? :helper-name string?}]

  ;; Infer the public boundary coeffects map from protocol call receivers.
  [:action/infer-coeffects-map
   {:qn string?}]

  ;; Assemble a compile-stage-fsm vector from discovered stages.
  [:action/pipeline-stage-vector
   {:qn string? :stage-prefix string?}]

  ;; Transactional RED/GREEN wrapper for pipeline refactor batches.
  [:action/refactor-pipeline-red-green
   {:qn string?}]

  ;; Install a machine-checkable contract on `qn`: a `(m/=> subject ...)`
  ;; satellite carrying the function schema AND the provenance of the
  ;; evidence behind it. Adds a form; never rewrites the subject.
  [:action/install-contract
   {:qn string? :schema vector? :provenance map?}]

  ;; The identity of composition: names no form and obliges no law of its own.
  :action/noop

  ;; Sequential composition: do each member in order. Built by `compose`,
  ;; which keeps it flat (no nested seq, no noop member).
  [:action/seq
   {:actions vector?}])

;; =============================================================================
;; Action → obligated laws
;; =============================================================================

(def ^:const law-effect-flows-inward  :law/effect-flows-inward)
(def ^:const law-deps-flow-inward     :law/deps-flow-inward)
(def ^:const law-behavior-preserved   :law/behavior-preserved)

(def action-laws
  "Map: Action variant → ordered vec of law-ids it MUST satisfy before it
   can be lowered to a patch. This table is the contract between the verb
   set and the guardrail layer (`action-algebra.law`). The laws themselves
   are the L3 stratification invariants made executable.

   `make-pure` is the deliberate exception that omits behaviour-preservation
   — it is a behaviour-changing verb, and pretending otherwise would make
   the law lie. Pipeline scaffold verbs are preview-first automation hooks;
   they must preserve behaviour when lowered to concrete patches.

   `install-contract` adds a contract satellite beside an untouched subject,
   so behaviour preservation is both required and checkable.

   The two composition variants carry no laws of their own: `noop` changes
   nothing, and a `seq` owes exactly what its members owe (`laws-for`)."
  {:action/extract-effect-to-boundary [law-effect-flows-inward
                                        law-deps-flow-inward
                                        law-behavior-preserved]
   :action/make-pure                  [law-effect-flows-inward]
   :action/move-form                  [law-effect-flows-inward
                                        law-deps-flow-inward
                                        law-behavior-preserved]
   :action/rename-symbol              [law-behavior-preserved]
   :action/inline-form                [law-behavior-preserved]
   :action/let-ok->fsm-pipeline       [law-behavior-preserved]
   :action/extract-stage              [law-behavior-preserved]
   :action/split-rebound-symbol       [law-behavior-preserved]
   :action/infer-coeffects-map        [law-behavior-preserved]
   :action/pipeline-stage-vector      [law-behavior-preserved]
   :action/refactor-pipeline-red-green [law-behavior-preserved]
   :action/install-contract           [law-behavior-preserved]
   :action/noop                       []
   :action/seq                        []})

(defn members
  "The member Actions of a `seq`, in order; [] for an atomic Action. A
   member that names no known verb is skipped, so a malformed seq reads as
   the members it does name."
  [action]
  (if (= :action/seq (:adt/variant action))
    (filterv #(and (map? %) (contains? action-laws (:adt/variant %)))
             (:actions action))
    []))

(defn laws-for
  "Return the ordered vec of law-ids the given Action must satisfy.
   Total over the ADT (every variant has an entry); returns [] for an
   unknown variant rather than throwing, so callers can treat an
   unrecognised verb as law-free + flag it upstream.

   A `seq` owes the union of its members' laws, in first-seen order."
  [action]
  (if (= :action/seq (:adt/variant action))
    (into [] (comp (mapcat laws-for) (distinct)) (members action))
    (get action-laws (:adt/variant action) [])))

;; =============================================================================
;; Address surface — which qns / files an Action touches
;; =============================================================================

(defn primary-qn
  "The canonical qn an Action operates on. Drives law lookups and the
   conformal delta's impact root."
  [action]
  (:qn action))

(defn qn-address [qn]
  {:addr/kind :qn :value qn})

(defn ns-address [ns]
  {:addr/kind :ns :value ns})

(defn file-address [file]
  {:addr/kind :file :value file})

(defn touched-files
  "Best-effort set of files an Action names directly. A `seq` names the
   union of its members' files; a `noop` names none."
  [action]
  (adt-case Action action
    :action/extract-effect-to-boundary #{}
    :action/make-pure                  #{}
    :action/move-form                  (let [f (:to-file action)]
                                         (if f #{f} #{}))
    :action/rename-symbol              #{}
    :action/inline-form                #{}
    :action/let-ok->fsm-pipeline       #{}
    :action/extract-stage              #{}
    :action/split-rebound-symbol       #{}
    :action/infer-coeffects-map        #{}
    :action/pipeline-stage-vector      #{}
    :action/refactor-pipeline-red-green #{}
    :action/install-contract           #{}
    :action/noop                       #{}
    :action/seq                        (into #{} (mapcat touched-files) (members action))))

;; =============================================================================
;; Composition — the free monoid over Action
;; =============================================================================

(def noop
  "The identity Action: `(compose noop a)` = `(compose a noop)` = `a`."
  {:adt/type :Action :adt/variant :action/noop})

(defn- atoms
  "The atomic Actions `a` stands for, in order: a seq contributes its
   members, a noop nothing, any other Action itself."
  [a]
  (case (:adt/variant a)
    :action/seq  (mapcat atoms (members a))
    :action/noop []
    [a]))

(defn compose
  "Sequential composition of Actions (do the first, then the next ...), the
   free monoid over Action with `noop` as identity. The result is in normal
   form, like `patch/concat-patch`: nested seqs are flattened and noops
   dropped, so zero atoms read as `noop`, one atom as that atom, and two or
   more as one flat `seq`. Associative by construction."
  [& actions]
  (let [as (into [] (mapcat atoms) actions)]
    (case (count as)
      0 noop
      1 (first as)
      {:adt/type :Action :adt/variant :action/seq :actions as})))

(defn touched-addresses
  "Typed addresses an Action names directly. A `seq` names the union of
   its members' addresses; a `noop` names none."
  [action]
  (let [primary (when-let [qn (:qn action)] #{(qn-address qn)})]
    (into (or primary #{})
          (adt-case Action action
            :action/extract-effect-to-boundary (if-let [b (:boundary-ns action)]
                                                 #{(ns-address b)}
                                                 #{})
            :action/make-pure                  #{}
            :action/move-form                  (if-let [f (:to-file action)]
                                                 #{(file-address f)}
                                                 #{})
            :action/rename-symbol              #{}
            :action/inline-form                #{}
            :action/let-ok->fsm-pipeline       #{}
            :action/extract-stage              #{}
            :action/split-rebound-symbol       #{}
            :action/infer-coeffects-map        #{}
            :action/pipeline-stage-vector      #{}
            :action/refactor-pipeline-red-green #{}
            :action/install-contract           #{}
            :action/noop                       #{}
            :action/seq                        (into #{} (mapcat touched-addresses)
                                                     (members action))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ActionSchema
  "An Action value as the address and law fns READ it: a map naming one of the
   closed verbs under `:adt/variant`. Permissive in on purpose, because callers
   build Actions as plain maps and leave optional slots (`:boundary-fn`) out,
   which `ActionMalli` would reject. It generates full variants: `ActionMalli`
   with its bare `(some-fn nil? string?)` slot read as `[:maybe :string]`,
   exactly the values that predicate accepts."
  [:map {:gen/schema (m/form (m/walk @(ns-resolve 'hive-carto.artisan.action-algebra.action
                                                  'ActionMalli)
                                     (m/schema-walker
                                      (fn [s] (if (= :fn (m/type s))
                                                (m/schema [:maybe :string])
                                                s)))))}
   [:adt/variant (into [:enum] (sort (keys action-laws)))]])

(def Address
  "A typed address an Action names: a qn, a namespace or a file."
  [:map [:addr/kind [:enum :qn :ns :file]] [:value :string]])

(m/=> laws-for [:=> [:cat [:maybe :map]] [:vector :keyword]])
(m/=> primary-qn [:=> [:cat [:maybe [:map [:qn {:optional true} [:maybe :string]]]]] [:maybe :string]])
(m/=> qn-address [:=> [:cat :string] Address])
(m/=> ns-address [:=> [:cat :string] Address])
(m/=> file-address [:=> [:cat :string] Address])
(m/=> touched-addresses [:=> [:cat ActionSchema] [:set Address]])
(m/=> touched-files [:=> [:cat ActionSchema] [:set :string]])
(m/=> members [:=> [:cat [:maybe :map]] [:vector ActionSchema]])
(m/=> compose [:=> [:cat [:* ActionSchema]] ActionSchema])
