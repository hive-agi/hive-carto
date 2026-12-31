;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.boundary
  "Effect boundary of the mallify driver: resolve target vars, purity-gate,
   exercise the workload, plan installs — and, unlike dev/contract_loop,
   APPLY AND KEEP the patches, retaining each inverse in the report.

   Effects live here only: var resolution, patch application, file reload,
   density re-scan. Planning stays in `core`; observation strategy stays
   behind the `workload` port."
  (:require [hive-carto.artisan.action-algebra.core :as aa]
            [hive-carto.artisan.action-algebra.infer :as infer]
            [hive-carto.artisan.action-algebra.resolve-ctx :as rctx]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.contract-density :as density]
            [hive-carto.candidate.mallify.core :as core]
            [hive-carto.candidate.mallify.workload :as workload]
            [hive-carto.carto-editing.patch-apply :as pa]
            [hive-carto.cartography.worker-jvm :as wj]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-carto.candidate.mallify.static.evidence :as static]
            [clojure.java.io :as io]))

(defn- ns-on-analysis-classpath?
  "True when `ns-sym`'s source is reachable from THIS JVM's classpath."
  [ns-sym]
  (let [base (-> (str ns-sym) (.replace "-" "_") (.replace "." "/"))]
    (boolean (some #(io/resource (str base %)) [".clj" ".cljc" ".cljs"]))))

(defn qn->var
  "The loaded var behind `qn`, or a typed err — never a reflection throw.

   Two distinct errors, because the remedies differ:
     :mallify/scope-not-on-analysis-classpath  the namespace's source is not
       reachable from this JVM. Runtime evidence resolves the var and observes
       calls, so it can only serve namespaces this process can load. Carries
       :ns and :analysis-jvm-dir.
     :mallify/unresolvable-var  the namespace is loadable but has no such var."
  [qn]
  (or (r/rescue nil (requiring-resolve (symbol qn)))
      (let [ns-sym (some-> (namespace (symbol qn)) symbol)]
        (if (and ns-sym (not (ns-on-analysis-classpath? ns-sym)))
          (r/err :mallify/scope-not-on-analysis-classpath
                 {:qn qn
                  :ns ns-sym
                  :analysis-jvm-dir (System/getProperty "user.dir")})
          (r/err :mallify/unresolvable-var {:qn qn})))))

(defn resolve-vars
  "Split `targets` into loadable vars and typed per-qn resolution failures."
  [targets]
  (reduce (fn [acc qn]
            (let [v (qn->var qn)]
              (if (var? v)
                (update acc :mallify/vars conj v)
                (assoc-in acc [:mallify/unresolvable qn] v))))
          {:mallify/vars [] :mallify/unresolvable {}}
          targets))

(defn default-ctx-fn
  "Territory resolution for install-contract via the carto index."
  [scope]
  (fn [qn]
    (rctx/resolve-ctx {:qn qn :scope scope :verb :action/install-contract})))

(defn- apply-planned!
  "Execute each planned patch, keeping the result on the row. A nil patch or a
   throwing op is a per-row status, never a batch abort."
  [planned]
  (mapv (fn [{:mallify/keys [patch] :as row}]
          (if (nil? patch)
            (assoc row :mallify/applied? false :mallify/apply-status :no-patch)
            (let [ok (r/rescue nil
                       (do (doseq [op (patch/flatten-patch patch)]
                             (pa/execute-op! op))
                           true))]
              (assoc row
                     :mallify/applied? (boolean ok)
                     :mallify/apply-status (if ok :applied :apply-threw)))))
        planned))

(defn- reload-files!
  "load-file each of `files` so the image carries the installed contracts.
   {file loaded?} — a failed reload is recorded, not thrown."
  [files]
  (into {}
        (map (fn [f] [f (boolean (r/rescue nil (do (load-file f) true)))]))
        (distinct files)))

(def runtime-in-shared-jvm-remedy
  "Why runtime evidence is refused in the host's shared JVM, and what to do."
  (str "runtime evidence resolves the target vars in THIS JVM, alter-var-root "
       "instruments them, and invokes them: in the host JVM that serves every "
       "agent, one agent's observation would wrap vars every other agent calls, "
       "and a workload that throws mid-restore leaves the wrappers installed. "
       "Use :evidence \"static\" (derives contracts from source, wraps nothing), "
       "or drive mallify from a REPL or worker JVM rooted at the scope."))

(defn runtime-plan
  "How the runtime evidence path may run for this request, as data.

   In a JVM the host is serving agents from (`worker-jvm/serving-jvm?`, or the
   caller's `:shared-jvm?` override) nothing may be resolved, wrapped, invoked
   or load-file'd in the shared image, so:
     :static-fallback  a source sweep is available: run :static instead, and
                       report the degradation
     :refuse           no sweep to fall back to: a typed refusal, never a
                       silent empty observation
   Anywhere else, and whenever the caller opts in with `:in-process-ok? true`,
   the answer is :run. -> {:mode :run|:static-fallback|:refuse :shared-jvm? bool}"
  [{:keys [evidence roots dirs in-process-ok? shared-jvm?]}]
  (let [static? (= :static evidence)
        shared? (if (some? shared-jvm?)
                  (boolean shared-jvm?)
                  (boolean (r/rescue nil (wj/serving-jvm?))))]
    {:shared-jvm? shared?
     :mode        (cond
                    (or static? (not shared?) (true? in-process-ok?)) :run
                    (seq (or (seq roots) dirs))                       :static-fallback
                    :else                                            :refuse)}))

(defn mallify!
  "Drive the loop over a scope's abstention queue and KEEP the result.

   `req`:
     :queue      ranked abstention-map rows (targets come from here)
     :top        target cap (default: whole queue)
     :evidence   :runtime (default) observes calls; :static derives from source
     :workload   IWorkload used to exercise the admitted vars (:runtime only)
     :roots      source dirs the static sweep reads (:static only; falls back
                 to :dirs)
     :scope      project scope for the default ctx resolution
     :world-hash world the observation is claimed of
     :apply?     false (default) plans only; true applies AND keeps patches
     :reload?    load-file touched files after apply (default true)
     :dirs       when given, density summary is measured before/after
     :ctx-fn / :plan-fn / :actions-fn  in-process collaborator overrides

   Observation happens only when NO action source is supplied. Under :static —
   or when a caller injects `:actions-fn` — nothing is resolved, wrapped or
   invoked: no workload runs and the purity gate does not apply, so an
   effectful subject the runtime path must refuse before instrumenting it is
   ordinary input here. Everything from the plan onward — certificate tier,
   patch, inverse, reload — is the one shared path.

   Under :static the default territory resolution is additionally backed by the
   sweep's own file index, so a subject the carto index cannot place is still
   installable: the source says where it lives.

   In the host's shared JVM (`runtime-plan`) the runtime path is not run at
   all: it degrades to :static when there is a sweep to derive from
   (:mallify/degraded says so), and is an `:mallify/runtime-evidence-in-shared-jvm`
   refusal when there is not. Applied patches are also NOT load-file'd there
   (:mallify/reload-skipped :shared-jvm). `:in-process-ok? true` overrides both,
   for a REPL or a worker JVM that owns its image.

   Returns the core PlanReport plus :mallify/applied rows (per-row status,
   inverses retained), :mallify/reloaded, :mallify/density-before/after,
   :mallify/workload-error when the workload itself failed, and
   :mallify/off-analysis-classpath when :runtime targets could not be resolved
   because this JVM cannot load their namespaces."
  [{:keys [scope queue top workload world-hash apply? reload? dirs ctx-fn plan-fn
           evidence roots actions-fn] :as req}]
  (let [{:keys [mode shared-jvm?]} (runtime-plan req)
        degraded (when (= :static-fallback mode)
                   {:from :runtime :to :static :reason :shared-jvm
                    :remedy runtime-in-shared-jvm-remedy})
        evidence (if degraded :static evidence)]
    (if (= :refuse mode)
      (r/err :mallify/runtime-evidence-in-shared-jvm
             {:scope scope :remedy runtime-in-shared-jvm-remedy})
      (let [static?  (= :static evidence)
            sweep    (or (seq roots) dirs)
            ctx-fn   (cond-> (or ctx-fn (default-ctx-fn scope))
                       (and static? (seq sweep)) (static/with-source-fallback sweep))
            plan-fn  (or plan-fn aa/plan)
            top      (or top (count queue))
            actions  (or (when (ifn? actions-fn) actions-fn)
                         (when static? (static/actions-fn sweep)))
            observe? (nil? actions)
            ;; UNBOUNDED, as staging was: the summaries carry no partial mark,
            ;; so a bounded scan would report a fraction of the scope as the
            ;; whole, and before/after could measure different file sets. The
            ;; queue's own bound is reported by the handler (:partial?).
            bound    {:budget-ms 0}
            before   (when (seq dirs)
                       (:density/summary (density/abstention-map (assoc bound :dirs dirs))))
            targets  (core/select-targets queue top)
            resolved (when observe? (resolve-vars targets))
            off-cp   (when observe?
                       (->> (vals (:mallify/unresolvable resolved))
                            (filter #(= :mallify/scope-not-on-analysis-classpath
                                        (:error %)))
                            (map :ns)
                            distinct
                            vec))
            gate     (when observe? (infer/gate-vars (:mallify/vars resolved)))
            exec     (when observe? (workload/exercise! workload (:purity/allowed gate)))
            report   (core/mallify-plan
                      (cond-> {:queue queue
                               :top top
                               :world-hash world-hash
                               :ctx-fn ctx-fn
                               :plan-fn plan-fn}
                        actions  (assoc :actions-fn actions)
                        observe? (assoc :exercised (if (r/ok? exec) (:ok exec) {})
                                        :refused (merge (:purity/refused gate)
                                                        (:mallify/unresolvable resolved)))))
            applied  (when apply? (apply-planned! (:mallify/planned report)))
            ;; A load-file in the host's shared JVM redefines vars every other
            ;; agent is calling, so the patched files are left for the next
            ;; reader to load: applied, reported, never installed in this image.
            reload?  (and apply? (not (false? reload?)) (not shared-jvm?))
            reloaded (when reload?
                       (reload-files!
                        (mapcat #(patch/patch-files (:mallify/patch %))
                                (filter :mallify/applied? applied))))
            after    (when (and apply? (seq dirs))
                       (:density/summary (density/abstention-map (assoc bound :dirs dirs))))]
        (cond-> (assoc report
                       :mallify/apply? (boolean apply?)
                       :mallify/evidence (if static? :static :runtime))
          (and exec (r/err? exec)) (assoc :mallify/workload-error exec)
          (seq off-cp)             (assoc :mallify/off-analysis-classpath
                                          {:namespaces off-cp
                                           :analysis-jvm-dir (System/getProperty "user.dir")
                                           :remedy (str "runtime evidence resolves the var in THIS JVM. "
                                                        "Re-run with :evidence \"static\" to derive contracts "
                                                        "from source without loading the scope, or drive "
                                                        "mallify from a REPL rooted at the scope.")})
          degraded                 (assoc :mallify/degraded degraded)
          applied                  (assoc :mallify/applied applied)
          reloaded                 (assoc :mallify/reloaded reloaded)
          (and apply? shared-jvm?) (assoc :mallify/reload-skipped :shared-jvm)
          before                   (assoc :mallify/density-before before)
          after                    (assoc :mallify/density-after after))))))

(m/=> runtime-plan [:=> [:cat :map] [:map [:mode :keyword] [:shared-jvm? :boolean]]])
(m/=> qn->var [:=> [:cat :string] :any])
(m/=> resolve-vars [:=> [:cat [:sequential :string]] :map])
(m/=> mallify! [:=> [:cat :map] :map])
