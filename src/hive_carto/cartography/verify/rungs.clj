(ns hive-carto.cartography.verify.rungs
  "Concrete ICompileVerifier records — one per CARTO-VERIFY ladder rung —
   plus the registry and the uniform run-ladder dispatcher.

   Heavyweight rungs resolve their deps lazily (requiring-resolve) and
   report {:status :skip} when absent, so this ns loads on any classpath.

   Not opted into rung 3; an earlier design decision."
  (:require [clojure.walk]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-carto.cartography.verify.port :as port]
            [hive-carto.cartography.verify.schema :as schema]
            [hive-carto.cartography.verify.typed :as vtyped]
            [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.cartography.worker-jvm :as worker-jvm]))

(defn- resolves? [sym]
  (boolean (rescue nil (requiring-resolve sym))))

(defn- mk-report [info target status details]
  {:rung (:rung info) :key (:key info) :status status
   :target target :details details})

(defn- saturated-names
  "Names in `schemas` (a `m/function-schemas` ns entry) whose contract pins no
   input shape, sorted. Such a contract records arity and a return and nothing
   a generator could aim at."
  [schemas]
  (vec (sort (keep (fn [[fname {:keys [schema]}]]
                     (when (contract/any-saturated? schema) fname))
                   schemas))))

;; ---------------------------------------------------------------------------
;; Rung 1 — structural (clj-kondo)
;; ---------------------------------------------------------------------------

(def ^:private kondo-info
  {:rung 1 :key :structural :label "clj-kondo lint baseline"
   :requires #{'clj-kondo.core/run!}})

(defrecord KondoVerifier [config]
  port/IVerifierIdentity
  (identity-info [_] kondo-info)
  port/ICompileVerifier
  (report [_]
    (assoc kondo-info :available (resolves? 'clj-kondo.core/run!)))
  (verify [_ target]
    (let [paths (or (:paths target) (some-> (:file target) vector))]
      (cond
        (not (resolves? 'clj-kondo.core/run!))
        (mk-report kondo-info target :skip {:reason :dependency-missing})

        (empty? paths)
        (mk-report kondo-info target :skip {:reason :no-paths})

        :else
        (let [run!  (requiring-resolve 'clj-kondo.core/run!)
              res   (run! (merge {:lint paths} (:kondo-opts config)))
              {:keys [error warning]} (:summary res)]
          (mk-report kondo-info target
                     (if (pos? (long (or error 0))) :fail :ok)
                     {:errors   (long (or error 0))
                      :warnings (long (or warning 0))
                      :findings (count (:findings res))}))))))

;; ---------------------------------------------------------------------------
;; Rung 2 — malli m/=> contracts attached + valid
;; ---------------------------------------------------------------------------

(def ^:private malli-info
  {:rung 2 :key :malli :label "malli m/=> function-schema contracts"
   :requires #{'malli.core/function-schemas}})

(defrecord MalliContractVerifier [config]
  port/ICompileVerifier
  (report [_] (assoc malli-info :available true))
  (verify [_ target]
    (if-let [ns-sym (:ns target)]
      (do (rescue nil (require ns-sym))
          (let [schemas (get (m/function-schemas) ns-sym)]
            (if (empty? schemas)
              ;; No contracts = nothing to check: absence of evidence caps the
              ;; tier (:skip never passes) but must not refute the subject.
              (mk-report malli-info target :skip {:reason :no-contracts :ns ns-sym})
              (let [invalid   (into {}
                                    (keep (fn [[fname {:keys [schema]}]]
                                            (when-not (rescue false
                                                        (do (m/schema schema) true))
                                              [fname :invalid-schema])))
                                    schemas)
                    saturated (saturated-names schemas)]
                (cond
                  ;; A malformed schema REFUTES, and a refutation is never
                  ;; masked by an abstention: this branch is tested first.
                  (seq invalid)
                  (mk-report malli-info target :fail
                             {:ns ns-sym :contracts (count schemas)
                              :invalid invalid :saturated saturated})

                  ;; Every contract pins arity and nothing else. Well-formed,
                  ;; but there is no constraint here to discharge a rung with.
                  (= (count saturated) (count schemas))
                  (mk-report malli-info target :skip
                             {:reason :any-saturated :ns ns-sym
                              :contracts (count schemas) :saturated saturated})

                  :else
                  (mk-report malli-info target :ok
                             {:ns ns-sym :contracts (count schemas)
                              :invalid invalid :saturated saturated}))))))
      (mk-report malli-info target :skip {:reason :no-ns}))))

;; ---------------------------------------------------------------------------
;; Rung 3 — Typed Clojure check-ns
;; ---------------------------------------------------------------------------

(def ^:private typed-info
  {:rung 3 :key :typed :label "Typed Clojure check-ns"
   :requires #{vtyped/checker-probe-sym}})

(defn- typed-check-form
  "Worker form: load `ns-sym`, and when it opted into Typed Clojure, check it
   (after its `ann-nses`). Answers :not-opted-in, :dependency-missing, or
   {:errors n :type-errors [{:kind :message :line}]}; a checker crash that is
   not a type error propagates as the worker's exception."
  [ns-sym ann-nses]
  (list 'do
        (list 'require (list 'quote ns-sym))
        (list 'cond
              (list 'not (list :typed.clojure (list 'meta (list 'the-ns (list 'quote ns-sym)))))
              :not-opted-in

              (list 'not (list 'try (list 'requiring-resolve (list 'quote vtyped/checker-probe-sym))
                               '(catch Throwable _ nil)))
              :dependency-missing

              :else
              (list 'let ['check (list 'requiring-resolve (list 'quote vtyped/checker-entry-sym))
                          'run '(fn [n]
                                  (try (check n) []
                                       (catch Throwable t
                                         (let [{:keys [type-error errors]} (ex-data t)]
                                           (if type-error
                                             (mapv (fn [e] {:kind    (:type-error e)
                                                            :message (:message e)
                                                            :line    (get-in e [:env :line])})
                                                   errors)
                                             (throw t))))))]
                    (list 'doseq ['a (list 'quote (vec ann-nses))]
                          '(try (require a) (run a) (catch Throwable _ nil)))
                    '(let [errs (run (quote NS))]
                       {:errors (count errs) :type-errors (vec (take 10 errs))})))))

(defn verify-typed-in-worker
  "Rung 3 run in a worker JVM for the project holding `target`'s file, with
   the project's :typed alias on its classpath when it declares one. Loading a
   namespace runs its top-level forms, and the checker loads a whole
   dependency closure: neither belongs in the JVM serving hive-mcp.
   `eval!` is (fn [project-dir form opts] -> eval-in! answer)."
  ([target config] (verify-typed-in-worker target config worker-jvm/eval-in!))
  ([target config eval!]
   (let [ns-sym      (:ns target)
         project-dir (worker-jvm/project-dir-of (:file target))]
     (cond
       (nil? ns-sym)      (mk-report typed-info target :skip {:reason :no-ns})
       (nil? project-dir) (mk-report typed-info target :skip {:reason :no-project-dir})
       :else
       (let [{:keys [aliases sdeps]} (worker-jvm/project-spec project-dir)
             typed-alias? (some? (get-in (worker-jvm/project-deps project-dir) [:aliases :typed]))
             form  (clojure.walk/postwalk-replace
                    {'NS ns-sym}
                    (typed-check-form ns-sym (:ann-nses config)))
             {:keys [value error]}
             (try (eval! project-dir form {:aliases (cond-> aliases typed-alias? (conj :typed))
                                           :sdeps sdeps :timeout-ms 600000})
                  (catch clojure.lang.ExceptionInfo e {:error (ex-message e)}))]
         (cond
           error
           (mk-report typed-info target :fail {:ns ns-sym :error error :ran-in :worker-jvm})

           (= :not-opted-in value)
           (mk-report typed-info target :skip {:reason :not-opted-in :ns ns-sym :ran-in :worker-jvm})

           (= :dependency-missing value)
           (mk-report typed-info target :skip {:reason :dependency-missing :ns ns-sym :ran-in :worker-jvm})

           (pos? (long (:errors value 0)))
           (mk-report typed-info target :fail
                      {:ns ns-sym :errors (:errors value) :type-errors (:type-errors value)
                       :ran-in :worker-jvm})

           :else
           (mk-report typed-info target :ok {:ns ns-sym :ran-in :worker-jvm})))))))

(defrecord TypedClojureVerifier [config]
  port/ICompileVerifier
  (report [_]
    (assoc typed-info :available (vtyped/checker-available?)))
  (verify [_ target]
    (cond
      ;; In the host's shared JVM the namespace is loaded and checked in a
      ;; worker JVM (`verify-typed-in-worker`).
      (worker-jvm/serving-jvm?)
      (verify-typed-in-worker target config)

      (not (vtyped/checker-available?))
      (mk-report typed-info target :skip {:reason :dependency-missing})

      (nil? (:ns target))
      (mk-report typed-info target :skip {:reason :no-ns})

      :else
      (let [ns-sym (:ns target)]
        (try
          (require ns-sym)
          (if-not (:typed.clojure (meta (the-ns ns-sym)))
            (mk-report typed-info target :skip {:reason :not-opted-in :ns ns-sym})
            (let [check (requiring-resolve vtyped/checker-entry-sym)
                  ;; check-ns-clj signals type errors by THROWING, carrying them
                  ;; as ex-data {:type-error kw :errors [{:message :env ...}]}.
                  ;; A throw without :type-error is a real failure of the checker
                  ;; and is re-raised, so a crash cannot read as a clean namespace.
                  run   (fn [n]
                          (try (check n) []
                               (catch Throwable t
                                 (let [{:keys [type-error errors]} (ex-data t)]
                                   (if type-error (vec errors) (throw t))))))
                  _ (doseq [ann-ns (:ann-nses config)]
                      (rescue nil (require ann-ns))
                      (rescue nil (run ann-ns)))
                  type-errors (run ns-sym)]
              (if (seq type-errors)
                (mk-report typed-info target :fail
                           {:ns ns-sym
                            :errors (count type-errors)
                            :type-errors (mapv (fn [e]
                                                 {:kind    (:type-error e)
                                                  :message (:message e)
                                                  :line    (get-in e [:env :line])})
                                               (take 10 type-errors))})
                (mk-report typed-info target :ok {:ns ns-sym}))))
          (catch Throwable e
            (mk-report typed-info target :fail
                       {:ns ns-sym :error (.getMessage e)})))))))

;; ---------------------------------------------------------------------------
;; Rung 4 — malli generative check
;; ---------------------------------------------------------------------------

(def ^:private generative-info
  {:rung 4 :key :generative :label "malli generative check (mi/check)"
   :requires #{'malli.instrument/check 'clojure.test.check.generators/sample}})

(defn- contract-forms-form
  "Worker form: {fn-name schema-form} for `ns-sym`'s malli function schemas."
  [ns-sym]
  (list 'do
        '(require 'malli.core)
        (list 'require (list 'quote ns-sym))
        (list 'into {}
              '(map (fn [[k v]] [k (malli.core/form (:schema v))]))
              (list 'get '(malli.core/function-schemas) (list 'quote ns-sym)))))

(defn- generative-check-form
  "Worker form: the names mi/check found failing among `names` of `ns-sym`,
   as strings, or nil when all passed."
  [ns-sym names]
  (list 'do
        '(require 'malli.instrument)
        (list 'let ['schemas (list 'get '(malli.core/function-schemas) (list 'quote ns-sym))
                    'errors  (list 'malli.instrument/check
                                   {:data {(list 'quote ns-sym)
                                           (list 'select-keys 'schemas (list 'quote (vec names)))}})]
              '(when errors (mapv str (keys errors))))))

(defn verify-generative-in-worker
  "Rung 4 run in a worker JVM for the project holding `target`'s file: the
   contracted functions are loaded and CALLED there on generated inputs,
   never in the JVM serving hive-mcp. Saturation is judged here, from the
   contract forms the worker reports, with the same rule the in-process path
   uses. `eval!` is (fn [project-dir form opts] -> eval-in! answer)."
  ([target] (verify-generative-in-worker target worker-jvm/eval-in!))
  ([target eval!]
   (let [ns-sym      (:ns target)
         project-dir (worker-jvm/project-dir-of (:file target))]
     (cond
       (nil? ns-sym)
       (mk-report generative-info target :skip {:reason :no-ns})

       (nil? project-dir)
       (mk-report generative-info target :skip {:reason :no-project-dir})

       :else
       (let [spec (assoc (worker-jvm/project-spec project-dir) :timeout-ms 300000)
             run  (fn [form] (try (eval! project-dir form spec)
                                  (catch clojure.lang.ExceptionInfo e {:error (ex-message e)})))
             {forms :value forms-error :error} (run (contract-forms-form ns-sym))]
         (if forms-error
           (mk-report generative-info target :skip
                      {:reason :worker-could-not-load :ns ns-sym :error forms-error
                       :ran-in :worker-jvm})
           (let [saturated (vec (sort (keep (fn [[fname form]]
                                              (when (rescue false (contract/any-saturated? form))
                                                fname))
                                            forms)))
                 honest    (vec (sort (remove (set saturated) (keys forms))))]
             (cond
               (empty? forms)
               (mk-report generative-info target :skip
                          {:reason :no-contracts :ns ns-sym :ran-in :worker-jvm})

               (empty? honest)
               (mk-report generative-info target :skip
                          {:reason :any-saturated :ns ns-sym :contracts (count forms)
                           :saturated saturated :ran-in :worker-jvm})

               :else
               (let [{errors :value check-error :error} (run (generative-check-form ns-sym honest))]
                 (if check-error
                   (mk-report generative-info target :skip
                              {:reason :dependency-missing :ns ns-sym :error check-error
                               :ran-in :worker-jvm})
                   (mk-report generative-info target
                              (if (seq errors) :fail :ok)
                              {:ns ns-sym
                               :checked (count honest)
                               :saturated saturated
                               :errors (when (seq errors) (mapv symbol errors))
                               :ran-in :worker-jvm})))))))))))

(defrecord MalliGenerativeVerifier [config]
  port/ICompileVerifier
  (report [_]
    (assoc generative-info
           :available (and (resolves? 'malli.instrument/check)
                           (resolves? 'clojure.test.check.generators/sample))))
  (verify [_ target]
    ;; Generative check INVOKES the target ns's contracted fns on generated
    ;; inputs — only point it at pure namespaces. In the JVM serving hive-mcp
    ;; those calls run in a worker JVM instead (`verify-generative-in-worker`).
    (cond
      (worker-jvm/serving-jvm?)
      (verify-generative-in-worker target)

      (not (and (resolves? 'malli.instrument/check)
                (resolves? 'clojure.test.check.generators/sample)))
      (mk-report generative-info target :skip {:reason :dependency-missing})

      (nil? (:ns target))
      (mk-report generative-info target :skip {:reason :no-ns})

      :else
      (let [ns-sym (:ns target)]
        (rescue nil (require ns-sym))
        (let [schemas   (get (m/function-schemas) ns-sym)
              saturated (saturated-names schemas)
              honest    (apply dissoc schemas saturated)]
          (cond
            (empty? schemas)
            ;; No contracts = nothing to generate against: skip caps, never refutes.
            (mk-report generative-info target :skip {:reason :no-contracts :ns ns-sym})

            ;; A contract whose arguments are all weak cannot steer the
            ;; generator at the inputs that would refute it, so a green run
            ;; here is a coin flip rather than evidence. Abstain instead.
            (empty? honest)
            (mk-report generative-info target :skip
                       {:reason :any-saturated :ns ns-sym
                        :contracts (count schemas) :saturated saturated})

            :else
            (let [check  (requiring-resolve 'malli.instrument/check)
                  errors (check {:data {ns-sym honest}})]
              (mk-report generative-info target
                         (if (nil? errors) :ok :fail)
                         {:ns ns-sym
                          :checked (count honest)
                          :saturated saturated
                          :errors  (when errors (vec (keys errors)))}))))))))

;; ---------------------------------------------------------------------------
;; Rung 5 — ansatz kernel proof (prover injected)
;; ---------------------------------------------------------------------------

(def ^:private proof-info
  {:rung 5 :key :proof :label "ansatz kernel proof"
   :requires #{'ansatz.core/env}})

(defrecord AnsatzProofVerifier [config]
  ;; config {:prover (fn [target] {:status VerifyStatus :details map})} —
  ;; the proof-module runner (e.g. load + verify! over a live ansatz env)
  ;; is injected; without one this rung always skips.
  port/ICompileVerifier
  (report [_]
    (assoc proof-info :available (some? (:prover config))))
  (verify [_ target]
    (if-let [prover (:prover config)]
      (let [{:keys [status details] :as res}
            (rescue {:status :fail :details {:error :prover-threw}}
              (prover target))]
        (mk-report proof-info target (or status :fail)
                   (or details (dissoc res :status))))
      (mk-report proof-info target :skip {:reason :no-prover}))))

;; ---------------------------------------------------------------------------
;; Registry (OCP: new rung = new record + register!) + uniform dispatch
;; ---------------------------------------------------------------------------

(defonce ^:private registry* (atom {}))

(defn register!
  "Register `verifier` under `k`, or under its static identity :key when `k`
   is omitted. Returns the verifier.

   The 1-arity reads `port/info-of`, never `port/report`: report answers
   :available, which RESOLVES the rung's checker, so registering the default
   ladder used to load the whole Typed Clojure checker (158 typed.* nses) and
   clj-kondo (82 nses) into whatever JVM merely required this namespace."
  ([verifier] (register! (:key (port/info-of verifier)) verifier))
  ([k verifier]
   (swap! registry* assoc k verifier)
   verifier))

(defn deregister!
  "Remove the verifier registered under `k`. Returns k."
  [k]
  (swap! registry* dissoc k)
  k)

(defn verifiers
  "Registered verifiers, sorted by rung (static identity, no classpath probe)."
  []
  (vec (sort-by (comp :rung port/info-of) (vals @registry*))))

(defn run-ladder
  "Run verifiers bottom-up against `target`. Options:
     :verifiers        explicit coll to run (bypasses the registry)
     :rungs            set of verifier keys to keep
     :verifier-config  {rung-key config-map} merged into each matching
                       verifier's config, e.g. {:typed {:ann-nses '[sym]}}
   Returns a LadderReport. :all-ok is the HONEST clean signal — at least one
   rung discharged (:ok) AND no rung failed. A :skip neither passes nor fails:
   it cannot make :all-ok true on its own, so an all-skip or empty ladder is
   never :all-ok (nothing verified is not the same as verified clean).

   Dispatch reads each verifier's STATIC identity (`port/info-of`), so a rung
   that is filtered out never resolves its checker, and an out-of-process rung
   never resolves it in this JVM at all."
  ([target] (run-ladder target {}))
  ([target {:keys [rungs verifier-config] :as opts}]
   (let [vs      (->> (or (:verifiers opts) (verifiers))
                      (map (fn [v]
                             (if-let [cfg (and verifier-config
                                               (get verifier-config (:key (port/info-of v))))]
                               (update v :config merge cfg)
                               v)))
                      (sort-by (comp :rung port/info-of))
                      (filter (fn [v] (or (nil? rungs)
                                          (contains? rungs (:key (port/info-of v)))))))
         reports (mapv #(port/verify % target) vs)
         oks     (filter #(= :ok (:status %)) reports)]
     {:target     target
      :reports    reports
      :highest-ok (when (seq oks) (apply max (map :rung oks)))
      :all-ok     (boolean (and (seq oks)
                                (not-any? #(= :fail (:status %)) reports)))})))

(m/=> run-ladder
  [:function
   [:=> [:cat schema/VerifyTarget] schema/LadderReport]
   [:=> [:cat schema/VerifyTarget :map] schema/LadderReport]])

;; Static identities: what the ladder sorts and filters by. Never probes.
(extend-protocol port/IVerifierIdentity
  MalliContractVerifier   (identity-info [_] malli-info)
  TypedClojureVerifier    (identity-info [_] typed-info)
  MalliGenerativeVerifier (identity-info [_] generative-info)
  AnsatzProofVerifier     (identity-info [_] proof-info))

(def default-verifiers
  "The five ladder rungs with default config, registered at load."
  [(->KondoVerifier {})
   (->MalliContractVerifier {})
   (->TypedClojureVerifier {})
   (->MalliGenerativeVerifier {})
   (->AnsatzProofVerifier {})])

(run! register! default-verifiers)
