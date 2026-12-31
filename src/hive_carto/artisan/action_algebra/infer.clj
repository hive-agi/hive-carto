;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.infer
  "Provide a function schema from OBSERVED calls — the evidence half of
   install-contract.

   `with-recording` wraps vars so a workload (a test run, a REPL session, a
   replayed trace) leaves behind the argument and return VALUES it actually
   produced; `infer-contract` hands those values to `malli.provider` and stamps
   the result with :inferred-runtime provenance naming how many samples and
   which world it saw.

   The inference REFUSES rather than guesses. No calls, or calls at more than
   one arity, abstain with a reason: a contract provided from one observed
   arity would speak for a domain that was never observed.

   Recording INVOKES the subject, and the behavioural oracle invokes it again
   with arguments generated from the installed schema. `gate-vars` therefore
   refuses to wrap a subject that reaches a known impure root, and refuses a
   subject whose purity cannot be determined — unknown is not pure. Both
   refusals are typed values that ride into `infer-actions`'s
   `:infer/abstained`, never a silent skip. `:allow-effects? true` opts out.

   Stratified: `arity-of`, `infer-contract` and `contract-action` are PURE over
   recorded calls; `gate-vars` reads source; only `with-recording` alters vars,
   and it restores them on every exit path."
  (:require [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.artisan.action-algebra.purity :as purity]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [malli.provider :as mp]))

(def Call
  "One observed invocation."
  [:map {:closed false}
   [:args [:vector :any]]
   [:ret :any]])

(def var->qn
  "\"ns/name\" for `v`. Re-exported from `purity/var-qn` so the inference path
   and the purity gate name a subject identically."
  #'purity/var-qn)

(defn- wrap-recorder
  [f sink]
  (fn [& args]
    (let [ret (apply f args)]
      (swap! sink conj {:args (vec args) :ret ret})
      ret)))

(defn- subject-qn
  "The qn `v` is refused or admitted under."
  [v]
  (if (var? v) (purity/var-qn v) (str v)))

(defn purity-refusal
  "A typed refusal for wrapping and invoking `v`, or nil when it may be.

   `(r/err :infer/effectful-subject {:qn q :effect-set #{..} :reason :effectful})`
   when the subject reaches a known impure root;
   `(r/err :infer/purity-unknown {:qn q :reason k})` when purity could not be
   determined, including when the analysis answered with something that is
   neither an ok nor an err. `opts` is passed through to `purity/effect-set`."
  [v opts]
  (let [res (purity/effect-set v opts)]
    (cond
      (r/err? res)
      (r/err :infer/purity-unknown (merge {:qn (subject-qn v)} (dissoc res :error)))

      (not (r/ok? res))
      (r/err :infer/purity-unknown {:qn (subject-qn v) :reason :analysis-malformed})

      (seq (:ok res))
      (r/err :infer/effectful-subject {:qn (subject-qn v)
                                       :effect-set (:ok res)
                                       :reason :effectful})

      :else nil)))

(defn gate-vars
  "Split `vars` into those a workload may invoke and those it may not.

   Returns `{:purity/allowed [var ..] :purity/refused {qn refusal}}`; each
   refusal is a `purity-refusal` value and `:purity/allowed` keeps the order of
   `vars`.

   `opts`:
     :allow-effects?  true permits a subject whose effect set is non-empty or
                      whose purity is undetermined to be wrapped and invoked
                      anyway; nothing is refused. Default false.
     :budget          defining forms `purity/effect-set` may read per subject.
     :effect-set-fn   var -> result, replacing the purity analysis."
  ([vars] (gate-vars vars {}))
  ([vars {:keys [allow-effects?] :as opts}]
   (if allow-effects?
     {:purity/allowed (vec vars) :purity/refused {}}
     (reduce (fn [acc v]
               (if-let [refusal (purity-refusal v opts)]
                 (assoc-in acc [:purity/refused (subject-qn v)] refusal)
                 (update acc :purity/allowed conj v)))
             {:purity/allowed [] :purity/refused {}}
             vars))))

(defn- gate-error
  "The headline refusal for gated `vars`: the first effectful subject in var
   order, else the first refusal, carrying every refusal under `:refused`."
  [vars refused]
  (let [qns  (map subject-qn vars)
        pick (or (first (filter #(= :infer/effectful-subject (:error (refused %))) qns))
                 (first (filter refused qns)))]
    (assoc (refused pick) :refused refused)))

(defn with-recording
  "Run `thunk` with every var in `vars` recording its calls.

   Returns `(r/ok {qn -> [Call ...]})`, or `(r/err :infer/workload-threw ...)`
   when `thunk` throws. The vars are restored on EVERY exit path, so a failed
   workload never leaves an instrumented image behind.

   Recording observes only calls that RETURNED; a throwing call widens the real
   domain beyond what was sampled, and is deliberately not evidence.

   Nothing is wrapped until every subject clears the purity gate. A subject
   that reaches a known impure root, or whose purity cannot be determined, is
   REFUSED with `(r/err :infer/effectful-subject {:qn :effect-set :reason})` or
   `(r/err :infer/purity-unknown {:qn :reason})`, carrying every refusal under
   `:refused` for `infer-actions`. `opts :allow-effects? true` permits an
   effectful or undetermined subject to be wrapped and invoked anyway; default
   false. See `gate-vars` for the remaining opts."
  ([vars thunk] (with-recording vars thunk {}))
  ([vars thunk opts]
   (let [vars    (vec vars)
         refused (:purity/refused (gate-vars vars opts))]
     (if (seq refused)
       (gate-error vars refused)
       (let [sinks     (into {} (map (fn [v] [v (atom [])])) vars)
             originals (into {} (map (fn [v] [v @v])) vars)]
         (try
           (doseq [v vars]
             (alter-var-root v (fn [f] (wrap-recorder f (get sinks v)))))
           (thunk)
           (r/ok (into {} (map (fn [[v s]] [(var->qn v) @s])) sinks))
           (catch Throwable t
             (r/err :infer/workload-threw
                    {:exception-class (.getName (class t))
                     :message (.getMessage t)
                     :recorded (into {} (map (fn [[v s]] [(var->qn v) (count @s)])) sinks)}))
           (finally
             (doseq [v vars]
               (alter-var-root v (constantly (get originals v)))))))))))

(defn arity-of
  [call]
  (count (:args call)))

(defn observed-arities
  "Sorted distinct arities across `calls`."
  [calls]
  (vec (sort (distinct (map arity-of calls)))))

(defn infer-contract
  "A function schema provided from `calls`, with the provenance of that
   inference.

   `(r/ok {:infer/schema [:=> [:cat in ...] out] :infer/provenance p
           :infer/samples n})`, or `(r/err :infer/abstain {:reason ...})` when
   the observation cannot honestly support a contract."
  ([calls] (infer-contract calls {}))
  ([calls {:keys [world-hash]}]
   (let [calls    (vec calls)
         arities  (observed-arities calls)]
     (cond
       (empty? calls)
       (r/err :infer/abstain {:reason :no-calls})

       (> (count arities) 1)
       (r/err :infer/abstain {:reason :mixed-arity :arities arities})

       :else
       (let [n      (first arities)
             inputs (r/rescue nil
                      (mapv (fn [i] (mp/provide (mapv #(nth (:args %) i) calls)))
                            (range n)))
             output (r/rescue nil (mp/provide (mapv :ret calls)))]
         (if (or (nil? inputs) (nil? output))
           (r/err :infer/abstain {:reason :unprovidable :arity n
                                  :samples (count calls)})
           (r/ok {:infer/schema [:=> (into [:cat] inputs) output]
                  :infer/provenance (contract/inferred-runtime (count calls)
                                                               world-hash)
                  :infer/samples (count calls)})))))))

(defn contract-action
  "The `:action/install-contract` Action value for `qn` from an `infer-contract`
   ok-value. PURE — the caller still plans, certifies and admits it."
  [qn inferred]
  (action/action :action/install-contract
                 {:qn qn
                  :schema (:infer/schema inferred)
                  :provenance (:infer/provenance inferred)}))

(defn infer-actions
  "Fold a `with-recording` result into `{qn -> Action}` plus the abstentions
   that could not be inferred, so a caller sees BOTH what it learned and what
   it still cannot say.

   `opts :refused` — a `gate-vars` `:purity/refused` map — lands under its qn
   in `:infer/abstained` and outranks any inference for that qn, so a subject
   the purity gate stopped stays a first-class, rankable abstention with its
   reason instead of a silent absence. Remaining opts go to `infer-contract`."
  ([calls-by-qn] (infer-actions calls-by-qn {}))
  ([calls-by-qn {:keys [refused] :as opts}]
   (reduce-kv
    (fn [acc qn refusal]
      (-> acc
          (update :infer/actions dissoc qn)
          (assoc-in [:infer/abstained qn] refusal)))
    (reduce-kv
     (fn [acc qn calls]
       (let [res (infer-contract calls opts)]
         (if (r/ok? res)
           (assoc-in acc [:infer/actions qn] (contract-action qn (:ok res)))
           (assoc-in acc [:infer/abstained qn] (dissoc res :error)))))
     {:infer/actions {} :infer/abstained {}}
     calls-by-qn)
    (or refused {}))))

(def ^:private RecordableVar
  "A var `with-recording` may wrap. Generates only this namespace's own pure
   helper, so a generated recording never re-roots a var the image depends on."
  [:fn {:gen/elements [#'arity-of]} var?])

(def ^:private Refusal
  "A purity-gate refusal value."
  [:map [:error [:enum :infer/effectful-subject :infer/purity-unknown]] [:qn :string]])

(def ^:private GateOpts
  "`gate-vars` opts. `:effect-set-fn` generates as the two determined
   answers, so a generated gate splits without reading source."
  [:map
   [:allow-effects? {:optional true} :boolean]
   [:budget {:optional true} [:int {:min 0 :max 50}]]
   [:effect-set-fn {:optional true}
    [:fn {:gen/elements [(constantly (r/ok #{})) (constantly (r/ok #{:io}))
                         (constantly (r/err :purity/undetermined {:qn "x/y" :reason :not-a-var}))]}
     ifn?]]])

(def ^:private InferOk
  "An `infer-contract` ok-value."
  [:map [:infer/schema [:cat {:gen/elements [[:=> [:cat :int] :int]]} [:= :=>] :any :any]]
   [:infer/provenance :map] [:infer/samples [:int {:min 1}]]])

(def ^:private Calls
  "Observed calls of ONE subject, generated at one arity of small ints so the
   provider has something to infer from."
  [:sequential {:gen/schema [:vector {:max 5} [:tuple :int :int]]
                :gen/fmap (fn [xs] (mapv (fn [[a b]] {:args [a] :ret b}) xs))}
   Call])

(m/=> purity-refusal [:=> [:cat purity/SubjectVar GateOpts] [:maybe Refusal]])
(m/=> gate-vars [:function
                 [:=> [:cat [:sequential purity/SubjectVar]]
                  [:map [:purity/allowed [:vector purity/SubjectVar]] [:purity/refused [:map-of :string Refusal]]]]
                 [:=> [:cat [:sequential purity/SubjectVar] GateOpts]
                  [:map [:purity/allowed [:vector purity/SubjectVar]] [:purity/refused [:map-of :string Refusal]]]]])
(m/=> with-recording [:function
                      [:=> [:cat [:sequential RecordableVar] [:fn {:gen/elements [(fn [] nil)]} ifn?]]
                       [:or [:map [:ok [:map-of :string [:vector Call]]]] [:map [:error :keyword]]]]
                      [:=> [:cat [:sequential RecordableVar] [:fn {:gen/elements [(fn [] nil)]} ifn?] GateOpts]
                       [:or [:map [:ok [:map-of :string [:vector Call]]]] [:map [:error :keyword]]]]])
(m/=> infer-contract [:function
                      [:=> [:cat Calls] [:or [:map [:ok InferOk]] [:map [:error [:= :infer/abstain]] [:reason :keyword]]]]
                      [:=> [:cat Calls [:map [:world-hash {:optional true} [:maybe [:string {:min 1}]]]]]
                       [:or [:map [:ok InferOk]] [:map [:error [:= :infer/abstain]] [:reason :keyword]]]]])
(m/=> contract-action [:=> [:cat :string InferOk] action/ActionSchema])
(m/=> infer-actions [:function
                     [:=> [:cat [:map-of :string Calls]]
                      [:map [:infer/actions [:map-of :string action/ActionSchema]] [:infer/abstained [:map-of :string :map]]]]
                     [:=> [:cat [:map-of :string Calls] [:map [:refused {:optional true} [:map-of :string Refusal]]]]
                      [:map [:infer/actions [:map-of :string action/ActionSchema]] [:infer/abstained [:map-of :string :map]]]]])

(m/=> var->qn [:=> [:cat purity/SubjectVar] :string])
(m/=> arity-of [:=> [:cat Call] [:int {:min 0}]])
(m/=> observed-arities [:=> [:cat [:sequential Call]] [:vector :int]])
