;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.binds
  "Built-in smell->formula wiring: the multi-dispatch bind-fn plus its
   predicates and default rule. A bind-fn is the DIP swap that turns a
   detected smell into the pure plan/plan inputs (bindings + facts +
   mode) — no hand-cut facts. Registering here (top-level side effect,
   like edges.clj) keeps rules.clj mechanism-only: a new formula's
   binding is a new ns, never an edit to `select`.

   `ladder->bindings` derives every multi-dispatch param mechanically
   from the smell: the port ns is a fresh sibling `<smell-ns>.<fn>`, the
   multi keeps the fn's short name, variants come from the ladder's
   branch keys, and the single rewrite delegates the original fn onto
   the port. Names are mechanical (not semantic) — the 0.8 rule
   confidence auto-applies; a human may rename via the authoring surface."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-carto.cartography.formulas.schema]
            [hive-carto.cartography.formulas.emit.names :as names]))

(def ^:private result-of
  [:or [:map [:ok :any]] [:map [:error :qualified-keyword]]])

;; =============================================================================
;; qn / ns helpers (pure)
;; =============================================================================

(defn- qn-ns   [qn] (subs qn 0 (str/last-index-of qn "/")))
(defn- qn-name [qn] (subs qn (inc (str/last-index-of qn "/"))))

(defn ns->path
  "Namespace string -> classpath-relative path segment (dots->slash,
   dashes->underscore). No extension."
  [ns]
  (-> ns (str/replace "." "/") (str/replace "-" "_")))

(defn- port-segment
  "Fn short-name -> a ns-safe segment: drop a trailing ?/! bang."
  [fname]
  (str/replace fname #"[?!]$" ""))

;; =============================================================================
;; Multi-dispatch bind-fn
;; =============================================================================

(defn ladder->bindings
  "Smell (a :case-ladder over `:dispatch-key`) -> r/ok :hive.formula/bind-out
   | r/err :formula/insufficient-smell. Derives multi-dispatch-params + facts
   mechanically; mode is :brownfield (the ladder already exists)."
  [{:keys [qn dispatch-key subject variant-keys args source requires file]
    :as _smell}]
  (if (or (nil? dispatch-key) (empty? variant-keys)
          (str/blank? (str source)) (empty? args))
    (r/err :formula/insufficient-smell {:qn qn})
    (let [sns       (qn-ns qn)
          fname     (qn-name qn)
          seg       (port-segment fname)
          base-ns   (str sns "." seg)
          subj      (or subject (first args))
          bindings  {:base-ns       base-ns
                     :base-path     (ns->path base-ns)
                     :multi-name    (symbol seg)
                     :dispatch-key  dispatch-key
                     :in-schema     [:map [dispatch-key :keyword]]
                     :out-schema    :any
                     :variants      (mapv (fn [k] {:key k}) variant-keys)
                     :value-objects {(keyword base-ns (name dispatch-key)) :keyword}
                     :rewrites      [{:qn qn :subject-arg subj}]}
          facts     {:nses  #{sns}
                     :forms {qn (cond-> {:file file :source source :args args}
                                  (seq requires) (assoc :requires requires))}}]
      (r/ok {:bindings bindings :facts facts :mode :brownfield}))))

(m/=> ladder->bindings [:=> [:cat :map] result-of])

;; =============================================================================
;; Predicates + default rule (OCP registration)
;; =============================================================================

(defn- case-ladder-kind? [smell] (= :case-ladder (:kind smell)))
(defn- has-dispatch-key? [smell] (some? (:dispatch-key smell)))
(defn- keyword-variants? [smell]
  (let [vs (:variant-keys smell)]
    (and (seq vs) (every? keyword? vs))))
(defn- multi-branch? [smell] (>= (long (or (:branch-count smell) 0)) 2))

(defn- multi-totality-kind? [smell] (= :multi-totality (:kind smell)))
(defn- has-arity? [smell] (some? (:arity smell)))
(defn- has-methods? [smell] (>= (long (or (:method-count smell) 0)) 1))

(def default-multi-dispatch-rule
  "Case/cond-on-kind ladder with >= 2 keyword branches -> the multi-dispatch
   formula. 0.8 > default-threshold, so a bound selection auto-applies."
  {:rule/id     :case-ladder->multi-dispatch
   :when        [:smell/case-ladder-kind :smell/has-dispatch-key
                 :smell/keyword-variants :smell/multi-branch]
   :formula     :multi-dispatch
   :bind-fn     :multi-dispatch/ladder->bindings
   :confidence  0.8})

;; =============================================================================
;; Multi-default bind-fn (totality gap -> inserted :default method)
;; =============================================================================

(defn split-src-path
  "Detector `file` + its namespace -> {:src-dir :base-path} addressing the same
   file PROJECT-RELATIVELY, or nil when `file` does not end with the ns's own
   `ns->path` (a file outside the convention cannot be addressed by a
   blueprint). `file` may be absolute: only the source root's last segment is
   kept, which is what a project-relative render needs."
  [file ns-str]
  (let [base-path (ns->path ns-str)
        suffix    (str base-path ".clj")]
    (when (str/ends-with? (str file) suffix)
      (let [head    (subs file 0 (- (count file) (count suffix)))
            src-dir (last (remove str/blank? (str/split head #"/")))]
        (when (seq (str src-dir))
          {:src-dir (str src-dir) :base-path base-path})))))

(defn totality-gap->bindings
  "Smell (a `:multi-totality` gap: a defmulti with no `:default` method) ->
   r/ok :hive.formula/bind-out | r/err :formula/insufficient-smell. The multi's
   OWN namespace is the target — the guard is inserted beside it, so mode is
   :brownfield and the ns must already be a fact."
  [{:keys [qn file arity variadic? multi-name] :as _smell}]
  (let [sns (when (and (string? qn) (str/includes? qn "/")) (qn-ns qn))
        loc (when (and sns file) (split-src-path file sns))]
    (if (or (nil? sns) (nil? loc) (nil? arity) (str/blank? (str multi-name)))
      (r/err :formula/insufficient-smell {:qn qn :file file})
      (r/ok {:bindings {:base-ns    sns
                        :base-path  (:base-path loc)
                        :src-dir    (:src-dir loc)
                        :multi-name (symbol (str multi-name))
                        :arity      arity
                        :variadic?  (boolean variadic?)
                        :err-key    (keyword sns "unhandled")}
             :facts    {:nses #{sns} :forms {}}
             :mode     :brownfield}))))

(m/=> totality-gap->bindings [:=> [:cat :map] result-of])

(def default-multi-default-rule
  "A defmulti with >= 1 method, a known arity and no `:default` -> the
   multi-default formula. Purely additive and fully mechanical, so 0.9."
  {:rule/id    :multi-totality->multi-default
   :when       [:smell/multi-totality-kind :smell/has-arity :smell/has-methods]
   :formula    :multi-default
   :bind-fn    :multi-default/totality-gap->bindings
   :confidence 0.9})

(defn taint->boundary-bindings
  "Smell (a `:purity-taint` defn reaching an impure root) -> r/ok
   :hive.formula/bind-out | r/err :formula/insufficient-smell. The boundary is
   a `.boundary` child of the target's OWN namespace; the hoisted body and its
   arglist are harvested from the rewrite target, so only the coordinates and
   the boundary fn's name are bound here."
  [{:keys [qn file args source requires] :as _smell}]
  (let [sns (when (and (string? qn) (str/includes? qn "/")) (qn-ns qn))
        loc (when (and sns file) (split-src-path file sns))]
    (if (or (nil? sns) (nil? loc) (empty? args) (str/blank? (str source)))
      (r/err :formula/insufficient-smell {:qn qn :file file})
      (r/ok {:bindings {:base-ns   sns
                        :base-path (:base-path loc)
                        :src-dir   (:src-dir loc)
                        :fn-name   (symbol (qn-name qn))
                        :rewrites  [{:qn qn}]}
             :facts    {:nses  #{sns}
                        :forms {qn (cond-> {:file file :source source :args args}
                                     (seq requires) (assoc :requires requires))}}
             :mode     :brownfield}))))

(defn- purity-taint-kind? [s] (= :purity-taint (:kind s)))
(defn- has-effects? [s] (boolean (seq (:effect-set s))))
(defn- direct-taint? [s] (true? (:direct? s)))

(def default-effect-boundary-rule
  "A defn whose OWN body reaches an impure root -> the effect-boundary formula.
   0.7 is below default-threshold, so a bound selection lands :needs-review."
  {:rule/id    :purity-taint->effect-boundary
   :when       [:smell/purity-taint-kind :smell/has-effects :smell/direct-taint]
   :formula    :effect-boundary
   :bind-fn    :effect-boundary/taint->boundary-bindings
   :confidence 0.7})

(defn bloat->private-bindings
  "Smell (an `:api-bloat` public def whose every caller is in its own ns) ->
   r/ok :hive.formula/bind-out | r/err :formula/insufficient-smell. The formula
   generates no namespace, so the bindings carry only the target's ns and the
   one rewrite; flipping the visibility token is the strategy's work."
  [{:keys [qn file source requires] :as _smell}]
  (let [sns (when (and (string? qn) (str/includes? qn "/")) (qn-ns qn))]
    (if (or (nil? sns) (str/blank? (str file)) (str/blank? (str source)))
      (r/err :formula/insufficient-smell {:qn qn :file file})
      (r/ok {:bindings {:base-ns  sns
                        :rewrites [{:qn qn}]}
             :facts    {:nses  #{sns}
                        :forms {qn (cond-> {:file file :source source}
                                     (seq requires) (assoc :requires requires))}}
             :mode     :brownfield}))))

(defn- api-bloat-kind? [s] (= :api-bloat (:kind s)))
(defn- undocumented-public? [s] (false? (:docstring? s)))

(def default-narrow-visibility-rule
  "An UNDOCUMENTED public def used only inside its own ns -> the
   narrow-visibility formula. 0.7 is below default-threshold: the call graph
   cannot see dynamic callers, so the flip is proposed, never applied. A
   DOCUMENTED one matches no rule — a docstring is a standing API claim."
  {:rule/id    :api-bloat->narrow-visibility
   :when       [:smell/api-bloat-kind :smell/undocumented-public]
   :formula    :narrow-visibility
   :bind-fn    :narrow-visibility/bloat->private-bindings
   :confidence 0.7})

(defn- register-rule-checked!
  "Register `rule` after validating it against the live pred/bind tables;
   throw on an invalid built-in rule (load-time teeth)."
  [rule]
  (let [res (rules/validate-rule rule {})]
    (if (r/err? res)
      (throw (ex-info "Invalid built-in formula rule" {:rule rule :error res}))
      (rules/register-rule! rule))))

(defn drift->repair-bindings
  "Smell (a `:schema-drift` malli satellite declaring fewer args than its
   subject takes) -> r/ok :hive.formula/bind-out | r/err
   :formula/insufficient-smell. The formula generates no namespace, so the
   bindings carry only the subject's ns and the one POSITION-addressed
   rewrite; growing the `:cat` is the strategy's work.

   The subject's own `:source`/`:args` still ride in the facts: the strategy
   re-derives the real arity from the arglist and refuses when it disagrees
   with the row, so a stale detector row cannot drive a rewrite."
  [{:keys [qn file line schema-col schema-text schema-arity defn-arity
           source args requires]
    :as   _smell}]
  (let [sns (when (and (string? qn) (str/includes? qn "/")) (qn-ns qn))]
    (if (or (nil? sns) (str/blank? (str file)) (str/blank? (str schema-text))
            (str/blank? (str source)) (nil? line) (nil? schema-col))
      (r/err :formula/insufficient-smell {:qn qn :file file})
      (r/ok {:bindings {:base-ns  sns
                        :rewrites [{:qn           qn
                                    :schema-text  schema-text
                                    :schema-line  line
                                    :schema-col   schema-col
                                    :schema-arity schema-arity
                                    :defn-arity   defn-arity}]}
             :facts    {:nses  #{sns}
                        :forms {qn (cond-> {:file file :source source}
                                     (seq args)     (assoc :args (vec args))
                                     (seq requires) (assoc :requires requires))}}
             :mode     :brownfield}))))

(defn gap->implement-bindings
  "Smell (a `:protocol-impl-gap` impl form missing protocol methods) -> r/ok
   :hive.formula/bind-out | r/err :formula/insufficient-smell. The formula
   generates no namespace, so the bindings carry the impl's ns, the protocol
   it fails to satisfy, and the signatures to stub; splicing them into the
   right section of the impl form is the strategy's work."
  [{:keys [qn file protocol-qn impl-form-type missing-signatures source requires]
    :as   _smell}]
  (let [sns (when (and (string? qn) (str/includes? qn "/")) (qn-ns qn))]
    (if (or (nil? sns) (str/blank? (str file)) (str/blank? (str source))
            (str/blank? (str protocol-qn)) (empty? missing-signatures))
      (r/err :formula/insufficient-smell {:qn qn :file file})
      (r/ok {:bindings {:base-ns  sns
                        :rewrites [{:qn                 qn
                                    :protocol-qn        protocol-qn
                                    :impl-form-type     impl-form-type
                                    :missing-signatures missing-signatures}]}
             :facts    {:nses  #{sns}
                        :forms {qn (cond-> {:file file :source source}
                                     (seq requires) (assoc :requires requires))}}
             :mode     :brownfield}))))

(defn- protocol-impl-gap-kind? [s] (= :protocol-impl-gap (:kind s)))

(defn- single-subject-impl?
  [s]
  (contains? #{"deftype" "defrecord" "extend-type"} (:impl-form-type s)))

(defn- has-missing-signatures?
  [s]
  (boolean (seq (:missing-signatures s))))

(def default-implement-protocol-methods-rule
  "An impl form missing methods of a protocol it declares -> the
   implement-protocol-methods formula. `extend-protocol` matches no rule: it
   names several types in one form, so an appended method has no unambiguous
   owner. 0.7 is below default-threshold — the generated bodies THROW, so the
   patch is a scaffold for a human, never a finished implementation."
  {:rule/id    :protocol-impl-gap->implement-protocol-methods
   :when       [:smell/protocol-impl-gap-kind :smell/single-subject-impl
                :smell/has-missing-signatures]
   :formula    :implement-protocol-methods
   :bind-fn    :implement-protocol-methods/gap->implement-bindings
   :confidence 0.7})

(defn- schema-drift-kind? [s] (= :schema-drift (:kind s)))

(defn- malli-fn-schema? [s] (= "=>" (:schema-head s)))

(defn- arity-grew?
  [{:keys [schema-arity defn-arity]}]
  (boolean (and (integer? schema-arity) (integer? defn-arity)
                (< schema-arity defn-arity))))

(def default-repair-schema-arity-rule
  "A malli function-schema declaring FEWER args than its subject defn takes ->
   the repair-schema-arity formula. Only the GROW direction matches: appending
   `:any` is honest because `:any` means unconstrained, while deciding WHICH
   declared arg type to drop is ambiguous and destroys a written contract, so
   the shrink case matches no rule at all. 0.7 is below default-threshold — a
   weakened contract is proposed, never applied."
  {:rule/id    :schema-drift->repair-schema-arity
   :when       [:smell/schema-drift-kind :smell/malli-fn-schema :smell/arity-grew]
   :formula    :repair-schema-arity
   :bind-fn    :repair-schema-arity/drift->repair-bindings
   :confidence 0.7})

(defn dead->remove-bindings
  "Smell (a `:dead-code` private def no observed caller reaches) -> r/ok
   :hive.formula/bind-out | r/err :formula/insufficient-smell. The formula
   generates nothing; `:form-type` rides along so the strategy can re-read the
   target's head before emitting the delete."
  [{:keys [qn file form-type source requires] :as _smell}]
  (let [sns (when (and (string? qn) (str/includes? qn "/")) (qn-ns qn))]
    (if (or (nil? sns) (str/blank? (str file)) (str/blank? (str source))
            (str/blank? (str form-type)))
      (r/err :formula/insufficient-smell {:qn qn :file file})
      (r/ok {:bindings {:base-ns  sns
                        :rewrites [{:qn qn :form-type (str form-type)}]}
             :facts    {:nses  #{sns}
                        :forms {qn (cond-> {:file file :source source}
                                     (seq requires) (assoc :requires requires))}}
             :mode     :brownfield}))))

(defn- dead-code-kind? [s] (= :dead-code (:kind s)))

(defn- private-def? [s] (= "private" (:visibility s)))

(defn- zero-callers? [s] (= 0 (:caller-count s)))

(defn- no-dynamic-dispatch? [s] (false? (:multimethod-upstream? s)))

(def default-remove-dead-form-rule
  "A PRIVATE def with zero observed callers and no multimethod upstream ->
   the remove-dead-form formula.

   Every other dead-code band matches NO rule. A public def may have consumers
   the scope's call graph cannot see, and a multimethod upstream means dynamic
   dispatch is hiding edges — proposing a deletion on either would be proposing
   it on an unknown. 0.5 is the lowest confidence any built-in rule carries:
   deletion is the one op that destroys code, and the call graph cannot see
   `requiring-resolve` or a var held in a map, so it is proposed and never
   applied."
  {:rule/id    :dead-code->remove-dead-form
   :when       [:smell/dead-code-kind :smell/private-def :smell/zero-callers
                :smell/no-dynamic-dispatch]
   :formula    :remove-dead-form
   :bind-fn    :remove-dead-form/dead->remove-bindings
   :confidence 0.5})

(defn orphan->remove-bindings
  "Smell (an `:orphaned-schema` satellite whose subject resolves to nothing)
   -> r/ok :hive.formula/bind-out | r/err :formula/insufficient-smell.

   The only bind-fn that does NOT wait for hydration. Every other brownfield
   formula fetches its target's source by qn; here the qn is the subject that
   resolves to nothing, which is the condition being repaired. The satellite's
   own `:schema-text` is therefore the target's source, and the strategy
   re-reads it to confirm the head and subject before emitting the delete."
  [{:keys [qn file line schema-col schema-text schema-head subject]
    :as   _smell}]
  (let [sns (when (and (string? qn) (str/includes? qn "/")) (qn-ns qn))]
    (if (or (nil? sns) (str/blank? (str file)) (str/blank? (str schema-text))
            (str/blank? (str subject)) (nil? line) (nil? schema-col))
      (r/err :formula/insufficient-smell {:qn qn :file file})
      (r/ok {:bindings {:base-ns  sns
                        :rewrites [{:qn          qn
                                    :subject     subject
                                    :schema-head schema-head
                                    :schema-line line
                                    :schema-col  schema-col}]}
             :facts    {:nses  #{sns}
                        :forms {qn {:file file :source schema-text}}}
             :mode     :brownfield}))))

(defn- orphaned-schema-kind? [s] (= :orphaned-schema (:kind s)))

(def default-remove-orphaned-schema-rule
  "A function-schema satellite whose subject resolves NOWHERE -> the
   remove-orphaned-schema formula. The detector already refuses a subject that
   resolves in its own file OR in the index, so what reaches here is a schema
   left dangling by a rename or a move: there is no function left for it to
   describe, and no coverage to generate from it. 0.5 matches the other
   deletion — a subject the index cannot see may still be reachable by a name
   the index cannot see."
  {:rule/id    :orphaned-schema->remove-orphaned-schema
   :when       [:smell/orphaned-schema-kind]
   :formula    :remove-orphaned-schema
   :bind-fn    :remove-orphaned-schema/orphan->remove-bindings
   :confidence 0.5})

(defn inline->caller-bindings
  "Smell (an `:inline-cand` private fn with exactly one caller) -> r/ok
   :hive.formula/bind-out | r/err :formula/insufficient-smell.

   The first bind-fn over TWO forms. The rewrite target is the CALLER, whose
   facts come from `:related` (filled by hydrate from `:related-qns`); the
   CALLEE rides in the rewrite entry and is deleted by the strategy. Both are
   refused unless their sources are present — an inline that cannot see the
   call site is not an inline."
  [{:keys [qn file caller-qn source related requires] :as _smell}]
  (let [caller  (get related caller-qn)
        callee? (and (string? qn) (str/includes? qn "/") (not (str/blank? (str source))))
        caller? (and (string? caller-qn) (str/includes? (str caller-qn) "/")
                     (not (str/blank? (str (:source caller))))
                     (not (str/blank? (str (:file caller)))))
        sns     (when caller? (qn-ns caller-qn))]
    (if (or (not callee?) (not caller?) (str/blank? (str file)))
      (r/err :formula/insufficient-smell {:qn qn :caller-qn caller-qn})
      (r/ok {:bindings {:base-ns  sns
                        :rewrites [{:qn            caller-qn
                                    :callee-qn     qn
                                    :callee-name   (qn-name qn)
                                    :callee-file   file
                                    :callee-source source}]}
             :facts    {:nses  #{sns}
                        :forms {caller-qn
                                (cond-> {:file (:file caller) :source (:source caller)}
                                  (seq (:args caller))     (assoc :args (vec (:args caller)))
                                  (seq (:requires caller)) (assoc :requires (:requires caller)))
                                qn
                                (cond-> {:file file :source source}
                                  (seq requires) (assoc :requires requires))}}
             :mode     :brownfield}))))

(defn- inline-cand-kind? [s] (= :inline-cand (:kind s)))

(defn- single-caller? [s] (= 1 (:caller-count s)))

(defn- same-namespace-caller?
  [{:keys [qn caller-qn]}]
  (boolean (and (string? qn) (string? caller-qn)
                (str/includes? qn "/") (str/includes? caller-qn "/")
                (= (qn-ns qn) (qn-ns caller-qn)))))

(def default-inline-into-caller-rule
  "A private fn with exactly ONE caller in its OWN namespace -> the
   inline-into-caller formula.

   The same-namespace gate is not a convenience: a `defn-` is only reachable
   from its own ns, so a caller recorded elsewhere means the index is
   describing something other than a plain private call — a macro expansion, a
   var held in a map, a stale row — and none of those may be inlined. 0.5
   matches the other formulas that DELETE code."
  {:rule/id    :inline-cand->inline-into-caller
   :when       [:smell/inline-cand-kind :smell/single-caller
                :smell/same-namespace-caller]
   :formula    :inline-into-caller
   :bind-fn    :inline-into-caller/inline->caller-bindings
   :confidence 0.5})

(defn move->relocate-bindings
  "Smell (a `:move-cand` whose every non-test caller lives in one OTHER
   namespace) -> r/ok :hive.formula/bind-out | r/err
   :formula/insufficient-smell | :formula/target-name-taken.

   The COLLISION check is the interesting half. `:related-qns` carries the
   target qn alongside the callers, so hydration answers `does B already
   define f?` through the same fetcher rather than a second port: facts coming
   back for the target qn mean the move would clash, and the bind refuses.

   Bindings carry one `:move` rewrite entry plus one `:caller` entry per
   caller — the planner drives the strategy once per entry, and this repair
   has two kinds of work."
  [{:keys [qn file target-ns target-qn caller-qns source related requires]
    :as   _smell}]
  (let [sns      (when (and (string? qn) (str/includes? qn "/")) (qn-ns qn))
        fname    (when sns (qn-name qn))
        callers  (map (fn [c] [c (get related c)]) caller-qns)
        usable?  (fn [[_ f]] (and (map? f)
                                  (not (str/blank? (str (:source f))))
                                  (not (str/blank? (str (:file f))))))
        tgt-file (some (fn [[_ f]] (:file f)) (filter usable? callers))]
    (cond
      (some? (:source (get related target-qn)))
      (r/err :formula/target-name-taken {:qn qn :target-qn target-qn})

      (or (nil? sns) (str/blank? (str file)) (str/blank? (str source))
          (str/blank? (str target-ns)) (empty? caller-qns)
          (nil? tgt-file) (not (every? usable? callers)))
      (r/err :formula/insufficient-smell {:qn qn :target-ns target-ns})

      :else
      (r/ok {:bindings {:base-ns     sns
                        :source-ns   sns
                        :target-ns   target-ns
                        :fn-name     fname
                        :rewrites    (into [{:role        :move
                                             :qn          qn
                                             :target-ns   target-ns
                                             :target-file tgt-file}]
                                           (map (fn [c] {:role      :caller
                                                         :qn        c
                                                         :source-ns sns
                                                         :fn-name   fname}))
                                           caller-qns)}
             :facts    {:nses  #{sns target-ns}
                        :forms (into {qn (cond-> {:file file :source source}
                                           (seq requires) (assoc :requires requires))}
                                     (map (fn [[c f]]
                                            [c (cond-> {:file (:file f) :source (:source f)}
                                                 (seq (:args f))     (assoc :args (vec (:args f)))
                                                 (seq (:requires f)) (assoc :requires (:requires f)))]))
                                     callers)}
             :mode     :brownfield}))))

(defn- move-cand-kind? [s] (= :move-cand (:kind s)))

(defn- no-own-ns-callers? [s] (= 0 (:own-ns-caller-count s)))

(defn- all-callers-in-target?
  [s]
  (and (true? (:single-target? s)) (= 0 (:other-external-count s))))

(def default-relocate-to-caller-ns-rule
  "A form whose every non-test caller lives in ONE other namespace, and none in
   its own -> the relocate-to-caller-ns formula.

   The gate is what makes the edit CLOSED: with a caller left in the source ns,
   or callers scattered across several namespaces, the move would break sites
   the delta does not touch. Those rows still surface to a human from the
   detector; they match no rule. 0.5 matches the other formulas that remove a
   form from where it currently lives."
  {:rule/id    :move-cand->relocate-to-caller-ns
   :when       [:smell/move-cand-kind :smell/no-own-ns-callers
                :smell/all-callers-in-target]
   :formula    :relocate-to-caller-ns
   :bind-fn    :relocate-to-caller-ns/move->relocate-bindings
   :confidence 0.5})

(def registered
  "Load-time registrations: preds, the bind-fns, the smell variants, then the
   rules."
  [(rules/register-pred! :smell/case-ladder-kind case-ladder-kind?)
   (rules/register-pred! :smell/has-dispatch-key has-dispatch-key?)
   (rules/register-pred! :smell/keyword-variants keyword-variants?)
   (rules/register-pred! :smell/multi-branch multi-branch?)
   (rules/register-pred! :smell/multi-totality-kind multi-totality-kind?)
   (rules/register-pred! :smell/has-arity has-arity?)
   (rules/register-pred! :smell/has-methods has-methods?)
   (rules/register-pred! :smell/purity-taint-kind purity-taint-kind?)
   (rules/register-pred! :smell/has-effects has-effects?)
   (rules/register-pred! :smell/direct-taint direct-taint?)
   (rules/register-pred! :smell/api-bloat-kind api-bloat-kind?)
   (rules/register-pred! :smell/undocumented-public undocumented-public?)
   (rules/register-pred! :smell/schema-drift-kind schema-drift-kind?)
   (rules/register-pred! :smell/malli-fn-schema malli-fn-schema?)
   (rules/register-pred! :smell/arity-grew arity-grew?)
   (rules/register-pred! :smell/protocol-impl-gap-kind protocol-impl-gap-kind?)
   (rules/register-pred! :smell/single-subject-impl single-subject-impl?)
   (rules/register-pred! :smell/has-missing-signatures has-missing-signatures?)
   (rules/register-pred! :smell/dead-code-kind dead-code-kind?)
   (rules/register-pred! :smell/private-def private-def?)
   (rules/register-pred! :smell/zero-callers zero-callers?)
   (rules/register-pred! :smell/no-dynamic-dispatch no-dynamic-dispatch?)
   (rules/register-pred! :smell/orphaned-schema-kind orphaned-schema-kind?)
   (rules/register-pred! :smell/inline-cand-kind inline-cand-kind?)
   (rules/register-pred! :smell/single-caller single-caller?)
   (rules/register-pred! :smell/same-namespace-caller same-namespace-caller?)
   (rules/register-pred! :smell/move-cand-kind move-cand-kind?)
   (rules/register-pred! :smell/no-own-ns-callers no-own-ns-callers?)
   (rules/register-pred! :smell/all-callers-in-target all-callers-in-target?)
   (rules/register-bind! :multi-dispatch/ladder->bindings ladder->bindings)
   (rules/register-bind! :multi-default/totality-gap->bindings
                         totality-gap->bindings)
   (rules/register-bind! :effect-boundary/taint->boundary-bindings
                         taint->boundary-bindings)
   (rules/register-bind! :narrow-visibility/bloat->private-bindings
                         bloat->private-bindings)
   (rules/register-bind! :repair-schema-arity/drift->repair-bindings
                         drift->repair-bindings)
   (rules/register-bind! :implement-protocol-methods/gap->implement-bindings
                         gap->implement-bindings)
   (rules/register-bind! :remove-dead-form/dead->remove-bindings
                         dead->remove-bindings)
   (rules/register-bind! :remove-orphaned-schema/orphan->remove-bindings
                         orphan->remove-bindings)
   (rules/register-bind! :inline-into-caller/inline->caller-bindings
                         inline->caller-bindings)
   (rules/register-bind! :relocate-to-caller-ns/move->relocate-bindings
                         move->relocate-bindings)
   (rules/register-variant! :case-ladder :hive.formula/smell.case-ladder)
   (rules/register-variant! :multi-totality :hive.formula/smell.multi-totality)
   (rules/register-variant! :purity-taint :hive.formula/smell.purity-taint)
   (rules/register-variant! :api-bloat :hive.formula/smell.api-bloat)
   (rules/register-variant! :schema-drift :hive.formula/smell.schema-drift)
   (rules/register-variant! :protocol-impl-gap
                            :hive.formula/smell.protocol-impl-gap)
   (rules/register-variant! :dead-code :hive.formula/smell.dead-code)
   (rules/register-variant! :orphaned-schema
                            :hive.formula/smell.orphaned-schema)
   (rules/register-variant! :inline-cand :hive.formula/smell.inline-cand)
   (rules/register-variant! :move-cand :hive.formula/smell.move-cand)
   (register-rule-checked! default-multi-dispatch-rule)
   (register-rule-checked! default-multi-default-rule)
   (register-rule-checked! default-effect-boundary-rule)
   (register-rule-checked! default-narrow-visibility-rule)
   (register-rule-checked! default-repair-schema-arity-rule)
   (register-rule-checked! default-implement-protocol-methods-rule)
   (register-rule-checked! default-remove-dead-form-rule)
   (register-rule-checked! default-remove-orphaned-schema-rule)
   (register-rule-checked! default-inline-into-caller-rule)
   (register-rule-checked! default-relocate-to-caller-ns-rule)])

(defn ladder->adt-bindings
  "Smell (an `:adt-sum` keyword `case` ladder with NO default branch) -> r/ok
   :hive.formula/bind-out | r/err :formula/insufficient-smell.

   Mirrors `ladder->bindings`: the sum lives in a fresh sibling ns
   `<smell-ns>.<fn>`, named `<Fn>Kind`, one field-less variant per ladder
   branch. The ladder cannot say what fields a variant carries, so none are
   invented; a human adds them. Mode is :brownfield (the ladder exists)."
  [{:keys [qn dispatch-key subject variant-keys args source requires file]
    :as _smell}]
  (if (or (not (and (string? qn) (str/includes? qn "/")))
          (nil? dispatch-key) (empty? variant-keys)
          (str/blank? (str source)) (empty? args))
    (r/err :formula/insufficient-smell {:qn qn})
    (let [sns      (qn-ns qn)
          seg      (port-segment (qn-name qn))
          base-ns  (str sns "." seg)
          subj     (or subject (first args))
          bindings {:base-ns       base-ns
                    :base-path     (ns->path base-ns)
                    :adt-name      (symbol (str (names/kebab->pascal seg) "Kind"))
                    :discriminator dispatch-key
                    :variants      (mapv (fn [k] {:key k}) variant-keys)
                    :rewrites      [{:qn qn :subject-arg subj}]}
          facts    {:nses  #{sns}
                    :forms {qn (cond-> {:file file :source source :args args}
                                 (seq requires) (assoc :requires requires))}}]
      (r/ok {:bindings bindings :facts facts :mode :brownfield}))))

(m/=> ladder->adt-bindings [:=> [:cat :map] result-of])

(defn- adt-sum-kind? [smell] (= :adt-sum (:kind smell)))
(defn- closed-ladder? [smell] (false? (:has-default? smell)))

(def default-adt-sum-rule
  "A keyword `case` ladder over a discriminator with >= 2 branches and NO
   default -> the adt-sum formula. The absent default is what makes the sum
   closed; a ladder that falls through is an open dispatch and belongs to
   multi-dispatch. 0.7 is below default-threshold: the generated variants carry
   no fields, so the patch is proposed for review, never auto-applied."
  {:rule/id    :adt-sum->adt-sum
   :when       [:smell/adt-sum-kind :smell/has-dispatch-key
                :smell/keyword-variants :smell/multi-branch
                :smell/closed-ladder]
   :formula    :adt-sum
   :bind-fn    :adt-sum/ladder->bindings
   :confidence 0.7})

(def adt-sum-registered
  "Load-time registrations of the adt-sum formula: preds, bind-fn, smell
   variant, rule. Kept apart from `registered` so adding a formula never edits
   another formula's registration list."
  [(rules/register-pred! :smell/adt-sum-kind adt-sum-kind?)
   (rules/register-pred! :smell/closed-ladder closed-ladder?)
   (rules/register-bind! :adt-sum/ladder->bindings ladder->adt-bindings)
   (rules/register-variant! :adt-sum :hive.formula/smell.adt-sum)
   (register-rule-checked! default-adt-sum-rule)])
