;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.ask
  "One entry point that picks the modality, and one that fuses structure with
   observed behaviour — the last two caps on the [CARTO-QUERY] epic
.

   `ask` decides between the modalities carto already has — a saved pattern, an
   AST template, a definition lookup, or the multi-modal tag/semantic/structural
   search — and ALWAYS reports which one it chose. An auto-router that hides its
   choice is unusable the moment it guesses wrong: the caller cannot tell a real
   zero from a mis-route.

   `understand` answers \"what is this and what does it actually do\" by putting
   the definition, its edges and its blast radius next to whatever has been
   OBSERVED of it at runtime. Evaluation is opt-in — see `observe`."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-carto.artisan.carto.read.neighbors :as neighbors]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.config :as cfg]
            [hive-carto.cartography.multi-search :as multi]
            [hive-carto.cartography.patterns.builtin]
            [hive-carto.cartography.patterns.core :as pcore]
            [hive-carto.cartography.patterns.kinds :as pkinds]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.runtime-trace :as rt]
            [hive-carto.cartography.worker-jvm :as worker-jvm]))

;; =============================================================================
;; Routing — an ordered rule chain, first match wins
;; =============================================================================

(defn read-sexpr
  "Read `s` as EDN, or nil when it is not readable. Never throws."
  [s]
  (when (string? s)
    (try (edn/read-string s)
         (catch Exception _ nil))))

(defn qn-string?
  "True for \"ns/name\" — one slash, no whitespace, both halves non-empty."
  [s]
  (boolean
   (and (string? s)
        (not (str/includes? s " "))
        (re-matches #"[^/\s]+/[^/\s]+" s))))

(defn- capture-form?
  "True when `x` is a capture symbol (`?name`) or a blank wildcard (`_` or
   `_&`), at any depth."
  [x]
  (cond
    (symbol? x) (let [n (name x)]
                  (or (= \? (first n)) (= n "_") (str/starts-with? n "_&")))
    (map? x) (boolean (some capture-form? (mapcat identity x)))
    (coll? x) (boolean (some capture-form? x))
    :else false))

(defn structural-map?
  "True when `m` is a structural TEMPLATE rather than a map of multi-search
   params: it holds a capture symbol or a `_` wildcard anywhere, at any depth.
   Only SYMBOLS count — a string value is a param, so
   {:query \"?not-a-capture\"} stays :multi. A map holding only `_` is still a
   template: `{:keys [_]}` says something structural."
  [m]
  (boolean (some (fn [[k v]] (or (capture-form? k) (capture-form? v))) m)))

(def default-rules
  "Ordered routing rules. Each is {:modality kw :match pred :params fn}; the
   first whose :match accepts the question decides. A new modality is a new rule
   plus a new `answer` method — this vector is data, not a cond.

   A map is overloaded: one holding captures is a structural TEMPLATE and is
   routed before the multi rule, which keeps the param-shaped maps it does not
   claim. `:modality` in the answer makes any mis-route visible."
  [{:modality :structural
    :match    (fn [q] (and (map? q) (structural-map? q)))
    :params   (fn [q _] {:pattern q})}

   {:modality :structural
    :match    (fn [q] (let [x (read-sexpr q)]
                        (and (map? x) (structural-map? x))))
    :params   (fn [q _] {:pattern (read-sexpr q)})}

   {:modality :multi
    :match    map?
    :params   (fn [q _] q)}

   {:modality :pattern
    :match    (fn [q] (and (keyword? q) (some? (pcore/get-pattern q))))
    :params   (fn [q _] {:pattern-key q})}

   {:modality :structural
    :match    seq?
    :params   (fn [q _] {:pattern q})}

   {:modality :structural
    :match    (fn [q] (seq? (read-sexpr q)))
    :params   (fn [q _] {:pattern (read-sexpr q)})}

   {:modality :definition
    :match    #'qn-string?
    :params   (fn [q _] {:qn q})}

   {:modality :multi
    :match    (constantly true)
    :params   (fn [q _] {:query (str q)})}])

(defn route
  "Pure: decide which modality answers `question`. Returns
   {:modality kw :params map :rule-index int}.

   `rules` defaults to `default-rules`; passing your own is how a caller
   overrides the routing without editing it."
  ([question] (route question nil))
  ([question opts] (route question opts default-rules))
  ([question opts rules]
   (let [[idx rule] (first (keep-indexed
                            (fn [i r] (when ((:match r) question) [i r]))
                            rules))]
     {:modality   (:modality rule)
      :params     ((:params rule) question opts)
      :rule-index idx})))

;; =============================================================================
;; Answering — open by construction
;; =============================================================================

(defmulti answer
  "Answer a routed question. Dispatches on :modality; a new modality is a new
   method, never an edit to the router."
  (fn [routed _opts] (:modality routed)))

(defmethod answer :multi
  [{:keys [params]} opts]
  (multi/multi-search (merge {:scope (:scope opts)} opts params)))

(defmethod answer :structural
  [{:keys [params]} opts]
  (let [hits (vec (pkinds/search-scope (:pattern params) opts))]
    {:hits hits :count (count hits)}))

(defmethod answer :pattern
  [{:keys [params]} opts]
  (pcore/run-pattern (:pattern-key params) opts))

(defmethod answer :definition
  [{:keys [params]} opts]
  (let [qn    (:qn params)
        scope (:scope opts)]
    {:qn         qn
     :definition (cq/carto-definition {:qn qn :scope scope})
     :callers    (vec (cq/carto-callers {:qn qn :scope scope}))
     :callees    (vec (cq/carto-callees {:qn qn :scope scope}))}))

(defmethod answer :default
  [{:keys [modality]} _opts]
  (throw (ex-info (str "No answer method for modality: " modality)
                  {:type     ::unknown-modality
                   :modality modality
                   :known    (vec (sort (keys (methods answer))))})))

(defn ask
  "Ask the codebase one question and let carto pick the modality.

   `question` may be a map (passed to multi-search), a keyword naming a saved
   pattern, an s-expression or its string form (structural), a \"ns/name\"
   (definition plus its edges), or any other string (multi-modal search).

   Returns {:question :modality :rule-index :result}. The modality is part of
   the answer on purpose: a caller who meant a pattern and got a semantic search
   must be able to see that, rather than reading an empty result as an absence."
  ([question] (ask question nil))
  ([question opts]
   (let [opts'  (assoc opts :scope (cfg/resolve-scope-or-pwd (:scope opts)))
         routed (route question opts')]
     (assoc routed
            :question (if (string? question) question (pr-str question))
            :scope    (:scope opts')
            :result   (answer routed opts')))))

;; =============================================================================
;; understand — structure ⊕ observed behaviour
;; =============================================================================

(defn- qn-observation
  "Project one per-qn accumulator into the reported shape."
  [qn acc]
  (let [calls  (get acc :calls 0)
        errors (get acc :errors 0)]
    {:observed?     (pos? calls)
     :qn            qn
     :calls         calls
     :errors        errors
     :error-rate    (rt/error-rate calls errors)
     :confidence    (rt/confidence calls errors)
     :arg-shapes    (vec (get acc :arg-shapes []))
     :return-shapes (vec (get acc :return-shapes []))}))

(defn- run-sample
  "Invoke `v` once per argument vector, recording each call into `rec`.

   Records DIRECTLY rather than through `runtime-trace/with-recording`: that
   instruments the var with a global `alter-var-root`, which perturbs every
   other caller in a shared JVM and, for a var the recorder itself depends on
   (`clojure.core/inc`), recurses until the process wedges. A deliberate sample
   already knows the callee and the arguments, so it needs no interception.

   A throwing sample is DATA — recorded as a failed observation and returned as
   :error — never a failed `understand`."
  [qn v rec sample]
  (mapv (fn [args]
          (let [t0 (System/nanoTime)]
            (try
              (let [value (apply @v args)]
                (rt/record! rec {:caller-qn    qn
                                 :ok?          true
                                 :duration-ns  (- (System/nanoTime) t0)
                                 :arg-shapes   (rt/infer-arg-shapes args)
                                 :return-shape (rt/infer-shape-tag value)})
                {:args (pr-str args) :value (pr-str value)})
              (catch Throwable t
                (rt/record! rec {:caller-qn    qn
                                 :ok?          false
                                 :duration-ns  (- (System/nanoTime) t0)
                                 :arg-shapes   (rt/infer-arg-shapes args)
                                 :return-shape :other})
                {:args (pr-str args) :error (ex-message t)}))))
        sample))

(defn sample-form
  "The form a worker JVM evaluates to run `sample` against `qn`: one call per
   argument vector, each answering {:ok? :duration-ns :value pr-str} or
   {:ok? false :duration-ns :error}, or :unresolved when the var does not
   load there."
  [qn sample]
  (list 'if-let ['v (list 'try (list 'requiring-resolve (list 'quote (symbol qn)))
                          '(catch Throwable _ nil))]
        (list 'mapv
              '(fn [args]
                 (let [t0 (System/nanoTime)]
                   (try
                     (let [value (apply @v args)]
                       {:ok? true :duration-ns (- (System/nanoTime) t0) :value (pr-str value)})
                     (catch Throwable t
                       {:ok? false :duration-ns (- (System/nanoTime) t0)
                        :error (.getMessage t)}))))
              (list 'quote (vec sample)))
        :unresolved))

(defn- return-shape-of-printed
  "The shape tag of a value a worker printed, or :other when the printed form
   is not plain data (an object, a function, a record reader tag)."
  [printed]
  (try (rt/infer-shape-tag (edn/read-string printed))
       (catch Exception _ :other)))

(defn- run-sample-in-worker
  "`run-sample`, executed in a worker JVM for `project-dir`: the sampled
   function runs there, and each call is recorded into `rec` here from the
   arguments and the printed return value."
  [qn project-dir rec sample]
  (let [{:keys [aliases sdeps]} (worker-jvm/project-spec project-dir)
        {:keys [value error]}   (worker-jvm/eval-in! project-dir (sample-form qn sample)
                                                     {:aliases aliases :sdeps sdeps
                                                      :timeout-ms 60000})]
    (cond
      error               {:error error}
      (= :unresolved value) :unresolved
      :else
      (mapv (fn [args {:keys [ok? duration-ns] :as run}]
              (rt/record! rec {:caller-qn    qn
                               :ok?          ok?
                               :duration-ns  duration-ns
                               :arg-shapes   (rt/infer-arg-shapes args)
                               :return-shape (if ok? (return-shape-of-printed (:value run)) :other)})
              (if ok?
                {:args (pr-str args) :value (:value run)}
                {:args (pr-str args) :error (:error run)}))
            sample value))))

(defn observe
  "The runtime half of `understand`.

   Evaluation is OPT-IN. Pass `:sample` — a vector of argument vectors — and the
   var is invoked once per sample with each call recorded, so the answer carries
   observed argument/return shapes and an error rate rather than a guess. Pass
   `:recorder` instead to read what an earlier recording already observed,
   invoking nothing.

   With neither, nothing is evaluated and :observed? is false WITH a reason.
   `understand` will not run a stranger's code as a side effect of being asked
   to explain it: most functions in a real tree are not pure — that is what the
   purity-taint detector is for — so an implicit sample call could write to a
   store, hit the network, or mutate an atom the caller never named."
  [qn {:keys [sample recorder] :as opts}]
  (cond
    (and (nil? sample) (nil? recorder))
    {:observed? false
     :reason    (str "no :sample and no :recorder — understand does not invoke a "
                     "function it was only asked to explain. Pass :sample [[arg ...] ...] "
                     "to evaluate, or :recorder to read an existing recording.")}

    (nil? sample)
    (let [snap (rt/snapshot recorder)]
      (assoc (qn-observation qn (get-in snap [:qns qn]))
             :source :recorder))

    ;; In the JVM serving hive-mcp the sampled function runs in a worker JVM:
    ;; loading and calling a stranger's code here would run its side effects
    ;; against the shared image, and a runaway sample could not be stopped.
    (worker-jvm/serving-jvm?)
    (let [project-dir (or (:project-dir opts)
                          (cfg/scope->project-dir (cfg/resolve-scope-or-pwd (:scope opts))))
          rec         (or recorder (rt/make-in-memory-recorder))
          runs        (try (run-sample-in-worker qn project-dir rec sample)
                           (catch clojure.lang.ExceptionInfo e {:error (ex-message e)}))]
      (cond
        (= :unresolved runs)
        {:observed? false
         :reason    (str "cannot resolve " qn " in a worker JVM for " project-dir)}

        (:error runs)
        {:observed? false
         :reason    (str "the sample could not run in a worker JVM: " (:error runs))}

        :else
        (assoc (qn-observation qn (get-in (rt/snapshot rec) [:qns qn]))
               :source :sample
               :ran-in :worker-jvm
               :runs   runs)))

    :else
    (if-let [v (try (requiring-resolve (symbol qn)) (catch Exception _ nil))]
      (let [rec  (or recorder (rt/make-in-memory-recorder))
            runs (run-sample qn v rec sample)]
        (assoc (qn-observation qn (get-in (rt/snapshot rec) [:qns qn]))
               :source :sample
               :runs   runs))
      {:observed? false
       :reason    (str "cannot resolve " qn " — a sample run needs the var loaded "
                       "in this image")})))

(defn understand
  "Everything carto knows about `qn`: its definition, its edges in both
   directions, the protocols it implements, its blast radius, and whatever has
   been observed of it at runtime (see `observe` — nothing is invoked unless you
   pass :sample).

   `:impact` is reported as :unavailable rather than omitted when the KG cannot
   answer, so a missing blast radius never reads as a radius of zero."
  ([qn] (understand qn nil))
  ([qn opts]
   (let [scope (cfg/resolve-scope-or-pwd (:scope opts))]
     {:qn         qn
      :scope      scope
      :definition (cq/carto-definition {:qn qn :scope scope})
      :callers    (vec (cq/carto-callers {:qn qn :scope scope}))
      :callees    (vec (cq/carto-callees {:qn qn :scope scope}))
      :implements (vec (cq/carto-implements {:qn qn :scope scope}))
      :implemented-by (vec (distinct (remove str/blank?
                                             (map :qn (neighbors/neighbor-rows
                                                       :in {:qn       qn
                                                            :scope    scope
                                                            :relation :implements})))))
      :impact     (or (try (query/query-impact qn {:scope scope})
                           (catch Exception e {:unavailable (ex-message e)}))
                      {:unavailable "query-impact returned nil"})
      :runtime    (observe qn opts)})))
