;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.verify.placement
  "WHERE the CARTO-VERIFY ladder's heavy rungs run: in this JVM, or in a
   short-lived worker JVM. Card [PERF-SPLIT] 20260807163914-5285d8be.

   The port is `verify.port/ICompileVerifier`; this namespace owns the two
   adapter families and the switch between them. The host never names a
   checker: it only answers `:host/shared-jvm?` (or `:verify/placement`)
   through `runtime.ports`, and `install-from-host!` (a carto post-init hook,
   the composition root) picks the placement from that answer.

     :in-process      the default rung records of `verify.rungs`. Each one
                      resolves its checker in THIS JVM when it runs.
     :out-of-process  rungs 1 (clj-kondo), 3 (Typed Clojure), 4 (generative)
                      and 5 (ansatz) evaluate in a `worker-jvm` worker, built
                      from the target project's deps plus the rung's alias,
                      over the worker's prepl (EDN on a socket, Clojure's own
                      transport: no dependency added to either side). This JVM
                      never loads typed.*, clj-kondo.* or ansatz.*. Rung 2
                      (malli contracts) stays here: malli is already loaded.

   Measured 2026-10-23 on a fresh :test:typed JVM: requiring verify.rungs
   alone used to load 158 typed.* and 82 clj-kondo.* namespaces, because the
   ladder dispatched through `port/report` (which probes availability). The
   ladder now dispatches through static identity (`port/info-of`).

   Every remote adapter takes its evaluator as `eval!`
   (fn [project-dir form opts] -> {:value v} | {:error msg}), default
   `worker-jvm/eval-in!`, so tests inject a fake instead of redefining vars."
  (:require [clojure.java.io :as io]
            [hive-carto.cartography.verify.port :as port]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-carto.cartography.worker-jvm :as worker-jvm]
            [hive-carto.runtime.ports :as ports]
            [hive-spi.log.ports :as log]))

(def placements #{:in-process :out-of-process})

(def kondo-coord
  "clj-kondo the structural worker resolves. Matches this repo's :test alias."
  '{clj-kondo/clj-kondo {:mvn/version "2026.10.20"}})

(defn- report* [info target status details]
  {:rung (:rung info) :key (:key info) :status status :target target
   :details (assoc details :ran-in :worker-jvm)})

(defn- safe-eval
  [eval! project-dir form opts]
  (try (eval! project-dir form opts)
       (catch clojure.lang.ExceptionInfo e
         {:error (ex-message e) :tag (:tag (ex-data e))})))

;; =============================================================================
;; Rung 1 — clj-kondo in a worker
;; =============================================================================

(def kondo-info
  {:rung 1 :key :structural :label "clj-kondo lint baseline (worker JVM)"
   :requires #{'clj-kondo.core/run!}})

(defn kondo-form
  "Worker form: lint `paths`, answer the error/warning/finding counts."
  [paths kondo-opts]
  (list 'do
        '(require 'clj-kondo.core)
        (list 'let ['res (list 'clj-kondo.core/run!
                               (list 'merge {:lint (vec paths)} kondo-opts))
                    '{:keys [error warning]} '(:summary res)]
              '{:errors   (long (or error 0))
                :warnings (long (or warning 0))
                :findings (count (:findings res))})))

(defrecord RemoteKondoVerifier [config eval!]
  port/IVerifierIdentity
  (identity-info [_] kondo-info)
  port/ICompileVerifier
  (report [_] (assoc kondo-info :available true))
  (verify [_ target]
    (let [paths       (or (:paths target) (some-> (:file target) vector))
          project-dir (some-> (first paths) worker-jvm/project-dir-of)]
      (cond
        (empty? paths)     (report* kondo-info target :skip {:reason :no-paths})
        (nil? project-dir) (report* kondo-info target :skip {:reason :no-project-dir})
        :else
        (let [{:keys [sdeps]} (worker-jvm/project-spec project-dir)
              {:keys [value error]}
              (safe-eval eval! project-dir (kondo-form paths (:kondo-opts config))
                         {:aliases [] :timeout-ms 300000
                          :sdeps (update (or sdeps {}) :deps merge kondo-coord)})]
          (cond
            error           (report* kondo-info target :skip {:reason :worker-failed :error error})
            (map? value)    (report* kondo-info target
                                     (if (pos? (long (:errors value 0))) :fail :ok) value)
            :else           (report* kondo-info target :skip {:reason :worker-failed
                                                              :value (pr-str value)})))))))

;; =============================================================================
;; Rung 3 — Typed Clojure in a worker
;; =============================================================================

(defn with-source-file
  "`target` with :file filled from its :ns when absent, by classpath resource
   lookup. The worker is chosen by the project holding that file, and a recipe
   hands the ladder only {:ns}. Nothing is loaded: io/resource reads no code."
  [{:keys [ns file] :as target}]
  (if (or file (nil? ns))
    target
    (let [base (-> (str ns) (.replace \- \_) (.replace \. \/))
          url  (some #(io/resource (str base %)) [".clj" ".cljc"])]
      (cond-> target
        (and url (= "file" (.getProtocol url))) (assoc :file (.getPath url))))))

(defrecord RemoteTypedVerifier [config eval!]
  port/IVerifierIdentity
  (identity-info [_] (port/info-of (rungs/->TypedClojureVerifier {})))
  port/ICompileVerifier
  (report [this] (assoc (port/identity-info this) :available true))
  (verify [_ target]
    (rungs/verify-typed-in-worker (with-source-file target) config eval!)))

;; =============================================================================
;; Rung 4 — malli generative check in a worker
;; =============================================================================

(defrecord RemoteGenerativeVerifier [config eval!]
  port/IVerifierIdentity
  (identity-info [_] (port/info-of (rungs/->MalliGenerativeVerifier {})))
  port/ICompileVerifier
  (report [this] (assoc (port/identity-info this) :available true))
  (verify [_ target]
    (rungs/verify-generative-in-worker (with-source-file target) eval!)))

;; =============================================================================
;; Rung 5 — ansatz kernel proof in a worker
;; =============================================================================

(defn carto-project-dir
  "hive-carto's own checkout, where the proofs/ root and the :ansatz alias
   live; nil when carto runs from a jar (the proof rung then skips)."
  []
  (some-> (io/resource "hive_carto/cartography/verify/placement.clj")
          (as-> u (when (= "file" (.getProtocol u)) (.getPath u)))
          worker-jvm/project-dir-of))

(defn prover-form
  "Worker form: run the ansatz prover over `target` there."
  [target]
  (list 'do
        '(require 'hive-carto.cartography.verify.ansatz-port)
        (list 'hive-carto.cartography.verify.ansatz-port/prover (list 'quote target))))

(defn remote-prover
  "An injectable :prover for `rungs/->AnsatzProofVerifier` that kernel-checks
   in a worker over hive-carto's checkout under the :ansatz alias."
  ([] (remote-prover worker-jvm/eval-in! (carto-project-dir)))
  ([eval! project-dir]
   (fn [target]
     (if-not project-dir
       {:status :skip :details {:reason :no-project-dir :ran-in :worker-jvm}}
       (let [{:keys [sdeps]} (worker-jvm/project-spec project-dir)
             {:keys [value error]}
             (safe-eval eval! project-dir (prover-form (select-keys target [:law :csimp]))
                        {:aliases [:ansatz] :sdeps sdeps :timeout-ms 600000})]
         (cond
           error        {:status :fail :details {:reason :worker-failed :error error
                                                 :ran-in :worker-jvm}}
           (map? value) (update value :details assoc :ran-in :worker-jvm)
           :else        {:status :fail :details {:reason :worker-failed
                                                 :value (pr-str value) :ran-in :worker-jvm}}))))))

;; =============================================================================
;; Composition
;; =============================================================================

(defn verifiers-for
  "The ladder for `placement`. opts: :eval! (default worker-jvm/eval-in!),
   :carto-dir (the proof rung's project, default `carto-project-dir`)."
  ([placement] (verifiers-for placement {}))
  ([placement {:keys [eval! carto-dir] :or {eval! worker-jvm/eval-in!}}]
   (case placement
     :in-process rungs/default-verifiers
     :out-of-process
     [(->RemoteKondoVerifier {} eval!)
      (rungs/->MalliContractVerifier {})
      (->RemoteTypedVerifier {} eval!)
      (->RemoteGenerativeVerifier {} eval!)
      (rungs/->AnsatzProofVerifier
       {:prover (remote-prover eval! (or carto-dir (carto-project-dir)))})])))

(defonce ^:private current* (atom :in-process))

(defn current
  "The placement last installed (:in-process until `install!` says otherwise)."
  []
  @current*)

(defn install!
  "Register the ladder for `placement` into the rung registry, replacing the
   five default rungs under their keys. Returns the placement."
  ([placement] (install! placement {}))
  ([placement opts]
   (when-not (placements placement)
     (throw (ex-info (str "unknown verify placement " (pr-str placement))
                     {:placement placement :known placements})))
   (doseq [v (verifiers-for placement opts)]
     (rungs/register! v))
   (reset! current* placement)
   placement))

(defn host-placement
  "The placement the host asks for: the `:verify/placement` port when the
   host installed one, else :out-of-process in a shared serving JVM and
   :in-process anywhere else (a dev REPL, a test JVM, a worker)."
  []
  (let [asked (try (when (ports/available? :verify/placement)
                     (keyword (name (ports/invoke! :verify/placement))))
                   (catch Throwable _ nil))]
    (cond
      (placements asked)          asked
      (worker-jvm/serving-jvm?)   :out-of-process
      :else                       :in-process)))

(defn install-from-host!
  "Post-init hook: install the placement `host-placement` answers."
  []
  (let [p (install! (host-placement))]
    (log/info "carto verify ladder placement" {:placement p})
    p))
