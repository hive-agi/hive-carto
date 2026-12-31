;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.formulas
  "Effectful MCP shell around the pure blueprint-formula kernel.

   Pipeline: load registry -> explicit lookup or rule selection -> plan ->
   lower -> pre-certify -> gate -> optional transactional apply. Preview is
   the default and always returns the certificate. Expected failures remain
   ordinary, stage-tagged data. `run-formula` accepts dependency injection so
   every effect is testable without global redefs."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.certified-recipe :as certified]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.recipes.vcs-refactor :as vcs-refactor]
            [hive-carto.cartography.verify.certificate :as certificate]
            [hive-carto.cartography.verify.producer :as producer]
            [clojure.java.io :as io]
            [hive-carto.cartography.config :as config]
            [hive-spi.wire.edn :as wire-edn]
            [hive-carto.cartography.formulas.verification :as verification]
            [hive-carto.cartography.formulas.hydrate :as hydrate]
            [rewrite-clj.zip :as z]
            [hive-carto.carto-editing.queries :as cq]
            [hive-shape.parse.meta :as pmeta]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.formulas.crystallize :as crystallize]
            [hive-carto.cartography.write-target :as write-target]))

(def ^:private command-name "carto_formula")

(defn- ->keyword [x]
  (cond
    (keyword? x) x
    (and (string? x) (not (str/blank? x)))
    (keyword (str/replace-first (str/trim x) #"^:" ""))
    :else nil))

(defn- ->bool [x default]
  (let [v (common/coerce-bool x)]
    (if (nil? v) default v)))

(def ^:private edn-input-keys
  [:bindings :facts :smell :required-facets])

(defn- decode-input-params [params]
  (reduce
   (fn [result param]
     (if (r/err? result)
       (reduced result)
       (let [decoded (wire-edn/read-edn-param (get (:ok result) param))]
         (if (r/err? decoded)
           (reduced
            (r/err (:error decoded)
                   (assoc (or (:data decoded)
                              (not-empty (dissoc decoded :error))
                              {})
                          :stage :input
                          :param param)))
           (r/ok (assoc (:ok result) param (:ok decoded)))))))
   (r/ok params)
   (filter #(contains? params %) edn-input-keys)))

(def ^:private formula-param-keys
  "Every key the closed `:carto/formula-args` trust boundary declares, plus the
   keys the carto boundary derives for the handler and the call-budget keys
   the dispatcher reads (`common/budget-param-keys`, set by `multi`).

   Projected from that schema rather than re-listed. The schema is what the MCP
   surface publishes and what formula-mcp-surface-test asserts on, so a key
   added there is accepted here with no second edit — and a key this handler
   reads that the schema never declared is unreachable over MCP by construction,
   which is how :post-tier stayed dead."
  (into (into common/derived-param-keys common/budget-param-keys)
        (comp (filter vector?) (map first))
        (get op-schemas/schemas :carto/formula-args)))

(defn- validate-input-params [params]
  (let [unexpected (set/difference (set (keys params))
                                   formula-param-keys)
        verification (:verification params)
        verification-keys
        (when (map? verification)
          (set (keys verification)))
        unexpected-verification
        (when verification-keys
          (set/difference verification-keys
                          #{:samples-by-qn "samples-by-qn"}))]
    (cond
      (seq unexpected)
      (r/err :formula/unexpected-params
             {:stage :input :unexpected unexpected})

      (and (some? verification) (not (map? verification)))
      (r/err :formula/invalid-verification
             {:stage :input :reason :expected-map})

      (seq unexpected-verification)
      (r/err :formula/unexpected-verification-params
             {:stage :input
              :unexpected unexpected-verification})

      :else
      (r/ok params))))

(defn- validate-decoded-input [params]
  (let [facts (:facts params)
        forms (when (map? facts)
                (or (:forms facts) (get facts "forms")))]
    (if (seq forms)
      (r/err :formula/untrusted-facts
             {:stage :input
              :reason "public form source facts lack trusted Carto provenance"})
      (r/ok params))))

(def ^:private caller-asserted-source-keys
  "Source text a request may NOT assert about a form. `hydrate/hydratable-keys`
   carry one form's facts; `:related` carries the same facts for every qn a
   smell lists under `:related-qns`.

   A detector row is trusted in-process because carto produced it. The same row
   RETYPED into an MCP request is not that row any more, so the coordinates are
   kept and the code is re-read: the request says WHERE, carto says WHAT."
  (conj (set hydrate/hydratable-keys) :related))

(defn- coordinates-only
  "`smell` with every caller-asserted source fact dropped, leaving the
   coordinates hydration resolves against."
  [smell]
  (apply dissoc smell caller-asserted-source-keys))

(defn- vouched-forms
  "{qn {:file :source}} for every form carto itself read while hydrating
   `smell` — its own :qn plus each entry of :related. The only source facts a
   selection may legitimately carry."
  [smell]
  (let [entry (fn [m] (select-keys m [:file :source]))
        self  (not-empty (str (:qn smell)))]
    (into (if (and self (:source smell)) {self (entry smell)} {})
          (keep (fn [[qn m]]
                  (when (and (string? qn) (:source m)) [qn (entry m)])))
          (:related smell))))

(defn- validate-selection-facts
  "A selection's source facts must be the source carto read. `vouched` comes
   from the hydrated smell; a :forms entry naming a qn carto never read, or
   carrying a file/source carto did not produce, is refused — whether it was
   hand-written by the requester or returned by an injected selector."
  [facts vouched]
  (let [forms (when (map? facts) (or (:forms facts) (get facts "forms")))
        unvouched (->> forms
                       (remove (fn [[qn form]]
                                 (= (select-keys form [:file :source])
                                    (get vouched (str qn)))))
                       (map (comp str first))
                       sort
                       vec)]
    (if (seq unvouched)
      (r/err :formula/untrusted-facts
             {:stage :input
              :reason "form source facts must be the source Carto read for the request's own coordinates"
              :unvouched unvouched})
      (r/ok facts))))

(defn- executable-apply? [params]
  (let [preview? (->bool (:preview? params)
                         (not (->bool (:apply? params) false)))]
    (and (->bool (:apply? params) false)
         (not preview?))))

(defn- result-data [res]
  (or (:data res) (not-empty (dissoc res :error))))

(defn- invoke-result [error-key f & args]
  (try
    (let [res (apply f args)]
      (if (or (r/ok? res) (r/err? res)) res (r/ok res)))
    (catch Throwable t
      (r/err error-key {:message (ex-message t)
                        :class (str (class t))}))))

(defn- stage-error [stage res]
  (r/err (:error res) (assoc (or (result-data res) {}) :stage stage)))

(defn- response-error [res]
  (let [data (or (result-data res) {})]
    {:command command-name
     :status :error
     :stage (:stage data)
     :error (:error res)
     :data (dissoc data :stage)}))

(defn- strongest-tier [declared requested]
  (let [floor (or declared :none)]
    (cond
      (nil? requested) floor
      (not (contains? certificate/tier-rank requested)) requested
      (not (contains? certificate/tier-rank floor)) floor
      (>= (long (certificate/tier-rank requested))
          (long (certificate/tier-rank floor))) requested
      :else floor)))

(defn- required-tier [params entry]
  (strongest-tier (get-in entry [:certify :required-tier] :none)
                  (->keyword (:required-tier params))))

(defn- required-facets [params entry]
  (let [declared (set (get-in entry [:certify :required-facets] #{}))
        raw (:required-facets params)
        requested (cond
                    (nil? raw) #{}
                    (set? raw) (into #{} (keep ->keyword) raw)
                    (sequential? raw) (into #{} (keep ->keyword) raw)
                    :else (if-let [k (->keyword raw)] #{k} #{}))]
    (set/union declared requested)))

(defn- patch-anchors [delta]
  (into #{}
        (comp (mapcat (fn [op]
                        (cond
                          (string? (:qn op)) [(:qn op)]
                          (seq (:moves op)) (keep :qn (:moves op))
                          :else [])))
              (filter string?))
        (:ops delta)))

(defn- fallback-pre-certify [{:keys [entry delta]}]
  ;; Absence of a verifier is absence of evidence, never proof.
  (r/ok
   {:certificate
    (producer/certify
     {:statuses {}
      :anchors (patch-anchors delta)
      :obligations (:obligations entry)
      :evidence {:pre-certifier :unavailable}})
    :facet-coverage
    {:covered #{}
     :missing (get-in entry [:certify :required-facets] #{})}}))

(defn- default-pre-certify [ctx]
  (if-let [f (common/try-resolve
              'hive-carto.cartography.formulas.certify/pre-certify)]
    (f ctx)
    (fallback-pre-certify ctx)))

(defn- default-post-certify [ctx]
  (if-let [f (common/try-resolve
              'hive-carto.cartography.formulas.certify/post-certify)]
    (f ctx)
    (r/err :formula/post-certifier-unavailable
           {:reason "post-certify is required for transactional apply"})))

(defn- default-resolve-apply-scope [scope]
  (if-not (and (string? scope) (not (str/blank? scope)))
    (r/err :formula/scope-required
           {:reason "transactional apply requires an explicit project scope"})
    (try
      (let [{:keys [project-id project-dir]}
            (config/resolve-scan-scope scope)
            root (.getCanonicalFile (io/file project-dir))]
        (if (.isDirectory root)
          (r/ok {:scope project-id
                 :project-dir (.getPath root)})
          (r/err :formula/unresolvable-scope
                 {:scope scope
                  :project-dir (.getPath root)
                  :reason :not-a-directory})))
      (catch Exception e
        (r/err :formula/unresolvable-scope
               {:scope scope
                :message (ex-message e)})))))

(defn- covered-facets [{:keys [facet-coverage certificate]}]
  (let [coverage (or facet-coverage
                     (get-in certificate [:evidence :facet-coverage]))
        passed? #(contains? #{true :ok :pass :passed :covered} %)]
    (cond
      (set? coverage) coverage
      (set? (:covered coverage)) (:covered coverage)
      (map? (:facets coverage))
      (into #{} (keep (fn [[k v]] (when (passed? v) k))) (:facets coverage))
      (map? coverage)
      (into #{} (keep (fn [[k v]] (when (passed? v) k))) coverage)
      :else #{})))

(defn- fallback-gate
  [{:keys [patch certificate] :as pre}
   {:keys [required-tier required-facets]}]
  (let [tier-result (certified/gate {:patch patch :certificate certificate}
                                    required-tier)
        covered (covered-facets pre)
        missing (set/difference (set required-facets) covered)]
    (cond
      (r/err? tier-result) tier-result
      (seq missing) (r/err :certificate/facet-shortfall
                           {:required (set required-facets)
                            :covered covered
                            :missing missing})
      :else (r/ok {:passed? true
                   :required-tier required-tier
                   :required-facets (set required-facets)}))))

(defn- default-gate [pre requirements]
  (if-let [f (common/try-resolve
              'hive-carto.cartography.formulas.certify/gate-pre)]
    (let [decision (f pre requirements)]
      (if (:pass? decision)
        (r/ok decision)
        (r/err (or (:reason decision) :certificate/refused)
               (:details decision))))
    (fallback-gate pre requirements)))

(defn- defn-arglist
  "First vector child of `source` — a defn's arglist — as simple symbols, or
   nil when the source is unparsable, multi-arity, or destructured."
  [source]
  (r/rescue nil
    (some->> (z/of-string source)
             z/down
             (iterate z/right)
             (take-while some?)
             (filter #(= :vector (z/tag %)))
             first
             z/sexpr
             (filterv simple-symbol?)
             not-empty)))

(defn ns-require-specs
  "The `:require` specs declared by `source`'s ns form, as
   :hive.formula/req-spec maps with nil keys dropped. nil when there is no ns
   form, no :require clause, or the source cannot be parsed."
  [source]
  (r/rescue nil
    (let [siblings (fn [loc] (take-while some? (iterate z/right loc)))
          head?    (fn [sym loc]
                     (and (= :list (z/tag loc))
                          (= sym (r/rescue nil (some-> loc z/down z/sexpr)))))]
      (when-let [ns-form (some (partial head? 'ns)
                               (siblings (z/of-string source)))]
        (when-let [req (some (partial head? :require)
                             (siblings (z/down ns-form)))]
          (not-empty
           (into []
                 (comp (map #(into {} (remove (comp nil? val)) %))
                       (filter (comp string? :ns)))
                 (pmeta/parse-require-clause req))))))))

(defn carto-source-fetcher
  "Source-facts fetcher over the carto index under `scope`, satisfying the
   `formulas.hydrate` port: qn -> {:file :source :args :requires} | nil.

   `:source` comes from `carto-source` — verbatim, read off disk.
   `carto-definition`'s :content cannot serve: on the semantic-qn path it is a
   COMPRESSED snippet whose multi-line bodies are replaced by the elision
   marker, so a `case` ladder read from it has no branches, `defn-arglist`
   finds no args, and a rewrite planned on it would write
   `; ... implementation` into the file.

   `:requires` are the target FILE's ns-form requires, which is what a
   rewrite strategy hoisting part of that file needs to carry along.

   `:file` is the copy in the checkout `scope` names
   (`write-target/qn-write-file`): a linked worktree's own copy when the
   index answered the parent's row. `definition-fn` (default
   `cq/carto-definition`) is the definition lookup port."
  ([scope] (carto-source-fetcher scope cq/carto-definition))
  ([scope definition-fn]
   (fn [qn]
     (r/rescue nil
       (when-let [row (first (definition-fn {:qn qn :scope scope}))]
         (let [file   (write-target/qn-write-file scope (:file row))
               source (cq/carto-source {:qn qn :scope scope :file file})
               reqs   (when file (ns-require-specs (r/rescue nil (slurp file))))]
           (when-not (str/blank? (str source))
             (cond-> {:source source}
               file                  (assoc :file file)
               (seq reqs)            (assoc :requires reqs)
               (defn-arglist source) (assoc :args (defn-arglist source))))))))))

(defn- default-hydrate
  "Fill source facts from the registered fetcher or scoped Carto index."
  [smell params]
  (hydrate/hydrate smell (or (hydrate/fetcher) (carto-source-fetcher (:scope params)))))

(def ^:private default-deps
  {:load-formulas! #'registry/load-edn-formulas!
   :get-formula #'registry/get-formula
   :select-formula #'rules/select
   :hydrate-fn #'default-hydrate
   :plan-fn #'plan/plan
   :lower-fn #'emit/delta->patch
   :pre-certify-fn #'default-pre-certify
   :post-certify-fn #'default-post-certify
   :gate-fn #'default-gate
   :resolve-scope-fn #'default-resolve-apply-scope
   :apply-fn #'vcs-refactor/refactor!
   :crystallize-fn #'crystallize/default-crystallize})

(defn- deps-for-delta [delta deps]
  (if (= :greenfield (:mode delta))
    (merge (verification/certifier-ports) deps)
    deps))

(defn- selection
  "Return {:sel selection-map :vouched {qn {:file :source}}}. Select on the
   hydrated smell; vouch only for source facts fetched by `hydrate-fn`."
  [params {:keys [select-formula hydrate-fn]}]
  (if-let [formula-id (->keyword (:formula params))]
    {:sel {:status :explicit
           :formula formula-id
           :mode (->keyword (:mode params))
           :bindings (:bindings params)
           :facts (or (:facts params) plan/empty-facts)}
     :vouched {}}
    (if (map? (:smell params))
      (let [threshold (:threshold params)
            opts (cond-> {}
                   (number? threshold) (assoc :threshold (double threshold)))
            smell (hydrate-fn (coordinates-only (:smell params)) params)]
        {:sel (select-formula (rules/hydrate smell) opts)
         :vouched (vouched-forms smell)})
      {:sel {:status :error :error :formula/missing-selector}
       :vouched {}})))

(defn- terminal-selection? [sel]
  (or (= :no-match (:status sel))
      (= :error (:status sel))
      (and (= :needs-review (:status sel)) (nil? (:bindings sel)))))

(defn- selection-response [sel registry-summary]
  (cond-> {:command command-name
           :status (:status sel)
           :selection sel
           :registry registry-summary}
    (= :error (:status sel))
    (assoc :stage :select :error (:error sel))))

(defn- lookup-step [ctx {:keys [get-formula]}]
  (let [res (invoke-result :formula/lookup-threw get-formula
                           (get-in ctx [:selection :formula]))]
    (cond
      (r/err? res) (stage-error :lookup res)
      (nil? (:ok res))
      (r/err :formula/unknown-formula
             {:stage :lookup :formula (get-in ctx [:selection :formula])})
      :else
      (let [entry (:ok res)
            tier (required-tier (:params ctx) entry)]
        (if-not (contains? certificate/tier-rank tier)
          (r/err :formula/invalid-required-tier
                 {:stage :input :required-tier tier
                  :available (set (keys certificate/tier-rank))})
          (r/ok (assoc ctx
                       :entry entry
                       :required-tier tier
                       :required-facets (required-facets (:params ctx) entry))))))))

(defn- plan-step [ctx {:keys [plan-fn]}]
  (let [sel (:selection ctx)
        input {:bindings (:bindings sel)
               :mode (:mode sel)
               :facts (or (:facts sel) plan/empty-facts)}
        res (invoke-result :formula/plan-threw plan-fn (:entry ctx) input)]
    (if (r/err? res)
      (stage-error :plan res)
      (r/ok (assoc ctx :delta (:ok res))))))

(defn- lower-step [ctx {:keys [lower-fn]}]
  (let [res (invoke-result :formula/lower-threw lower-fn (:delta ctx))]
    (if (r/err? res)
      (stage-error :lower res)
      (r/ok (assoc ctx :patch (:ok res))))))

(defn- certify-step
  [ctx deps]
  (let [deps (deps-for-delta (:delta ctx) deps)
        {:keys [pre-certify-fn materializer ladder-runner test-runner
                test-profile facet-coverage test-result]} deps
        request {:entry (:entry ctx)
                 :delta (:delta ctx)
                 :patch (:patch ctx)
                 :scope (get-in ctx [:params :scope])
                 :required-tier (:required-tier ctx)
                 :required-facets (:required-facets ctx)
                 :test-profile test-profile
                 :facet-coverage facet-coverage
                 :test-result test-result
                 :materializer materializer
                 :ladder-runner ladder-runner
                 :test-runner test-runner}
        res (invoke-result :formula/pre-certify-threw pre-certify-fn request)]
    (cond
      (r/err? res) (stage-error :pre-certify res)
      (nil? (get-in res [:ok :certificate]))
      (r/err :certificate/missing
             {:stage :pre-certify
              :reason "pre-certifier returned no certificate"})
      :else
      (r/ok (assoc ctx
                   :pre (assoc (:ok res) :patch (:patch ctx))
                   :certifier-deps deps)))))

(defn- build-plan [ctx deps]
  (let [planned (r/let-ok [looked-up (lookup-step ctx deps)]
                  (plan-step looked-up deps))]
    (if (or (r/err? planned) (get-in planned [:ok :delta :action-plan]))
      planned
      (r/let-ok [lowered (lower-step (:ok planned) deps)]
        (certify-step lowered deps)))))

(defn- gate-summary [gate-result]
  (if (r/ok? gate-result)
    (merge {:passed? true}
           (when (map? (:ok gate-result)) (:ok gate-result)))
    {:passed? false
     :error (:error gate-result)
     :data (result-data gate-result)}))

(defn- post-certify-request [ctx deps apply-data]
  (let [params (:params ctx)
        entry (:entry ctx)]
    {:entry entry
     :delta (:delta ctx)
     :patch (:patch ctx)
     :scope (:scope params)
     :post-tier (strongest-tier (get-in entry [:certify :post-tier] :none)
                                (->keyword (:post-tier params)))
     :required-facets (:required-facets ctx)
     :test-profile (:post-test-profile deps)
     :facet-coverage (:post-facet-coverage deps)
     :test-result (:post-test-result deps)
     :materializer (:post-materializer deps)
     :ladder-runner (:post-ladder-runner deps)
     :test-runner (:post-test-runner deps)
     :evidence {:apply-result apply-data}}))

(defn- post-verify-callback [ctx deps]
  (fn [apply-data]
    (let [request (post-certify-request ctx deps apply-data)
          result (invoke-result :formula/post-certify-threw
                                (:post-certify-fn deps) request)]
      (if (r/err? result)
        (r/err :formula/post-certify-failed
               {:cause (:error result)
                :detail (result-data result)})
        (let [post (:ok result)
              decision (:gate post)]
          (cond
            (nil? decision)
            (r/err :certificate/post-gate-missing
                   {:certificate (:certificate post)})

            (:pass? decision)
            (r/ok post)

            :else
            (r/err (or (:reason decision)
                       :certificate/post-shortfall)
                   {:gate decision
                    :certificate (:certificate post)
                    :assessment (:assessment post)})))))))

(def ^:private file-op-variants
  #{:patch/delete-form
    :patch/insert-form
    :patch/replace-form
    :patch/add-require
    :patch/remove-require
    :patch/create-file
    :patch/alias-def
    :patch/edn-assoc-in
    :patch/edn-dissoc-in
    :patch/insert-declare})

(defn- canonical-project-root [scope project-dir]
  (try
    (let [root (.getCanonicalFile (io/file project-dir))]
      (if (.isDirectory root)
        (r/ok root)
        (r/err :formula/unresolvable-scope
               {:scope scope
                :project-dir (.getPath root)
                :reason :not-a-directory})))
    (catch Exception e
      (r/err :formula/unresolvable-scope
             {:scope scope
              :project-dir project-dir
              :message (ex-message e)}))))

(defn- normalize-file-under-root [root file]
  (if-not (and (string? file) (not (str/blank? file)))
    (r/err :formula/patch-file-missing {:file file})
    (try
      (let [raw (io/file file)
            joined (if (.isAbsolute raw) raw (io/file root file))
            candidate (.getCanonicalFile joined)
            root-path (.toPath root)
            candidate-path (.toPath candidate)]
        (if (and (not= root-path candidate-path)
                 (.startsWith candidate-path root-path))
          (r/ok (.getPath candidate))
          (r/err :formula/patch-outside-scope
                 {:file file
                  :resolved-file (.getPath candidate)
                  :project-dir (.getPath root)})))
      (catch Exception e
        (r/err :formula/patch-file-invalid
               {:file file
                :project-dir (.getPath root)
                :message (ex-message e)})))))

(defn- normalize-atomic-op [root op]
  (let [top-file (:file op)
        target-file (get-in op [:target :file])]
    (if (and (nil? top-file) (nil? target-file))
      (r/err :formula/patch-file-missing
             {:variant (:adt/variant op)})
      (let [top-result (when (some? top-file)
                         (normalize-file-under-root root top-file))
            target-result (when (some? target-file)
                            (normalize-file-under-root root target-file))]
        (cond
          (and top-result (r/err? top-result)) top-result
          (and target-result (r/err? target-result)) target-result
          (and top-result target-result
               (not= (:ok top-result) (:ok target-result)))
          (r/err :formula/conflicting-patch-files
                 {:file (:ok top-result)
                  :target-file (:ok target-result)})
          :else
          (r/ok
           (cond-> op
             top-result (assoc :file (:ok top-result))
             target-result (assoc-in [:target :file] (:ok target-result)))))))))

(defn- normalize-apply-patch [root patch]
  (let [variant (:adt/variant patch)]
    (cond
      (= :patch/empty variant)
      (r/ok patch)

      (= :patch/concat variant)
      (loop [remaining (:patches patch)
             normalized []]
        (if-let [child (first remaining)]
          (let [result (normalize-apply-patch root child)]
            (if (r/err? result)
              result
              (recur (rest remaining) (conj normalized (:ok result)))))
          (r/ok (assoc patch :patches normalized))))

      (contains? file-op-variants variant)
      (normalize-atomic-op root patch)

      :else
      (r/err :formula/unsupported-patch
             {:variant variant}))))

(defn- prepare-apply [ctx deps]
  (let [requested-scope (get-in ctx [:params :scope])]
    (if-not (and (string? requested-scope)
                 (not (str/blank? requested-scope)))
      (r/err :formula/scope-required
             {:stage :apply-scope
              :reason "transactional apply requires an explicit project scope"})
      (let [resolved (invoke-result :formula/scope-resolve-threw
                                    (:resolve-scope-fn deps)
                                    requested-scope)]
        (if (r/err? resolved)
          (stage-error :apply-scope resolved)
          (let [{:keys [scope project-dir]} (:ok resolved)
                root-result (canonical-project-root scope project-dir)]
            (if (r/err? root-result)
              (stage-error :apply-scope root-result)
              (let [patch-result
                    (normalize-apply-patch (:ok root-result) (:patch ctx))]
                (if (r/err? patch-result)
                  (stage-error :apply-patch patch-result)
                  (r/ok {:scope scope
                         :project-dir (.getPath (:ok root-result))
                         :patch (:ok patch-result)}))))))))))

(defn- caller-verification-options [params]
  (letfn [(plain-data? [x]
            (cond
              (fn? x) false
              (map? x) (every? (fn [[k v]]
                                 (and (plain-data? k) (plain-data? v)))
                               x)
              (coll? x) (every? plain-data? x)
              :else true))]
    (let [raw (:verification params)
          samples (when (map? raw)
                    (or (:samples-by-qn raw)
                        (get raw "samples-by-qn")))]
      (if (and (some? samples) (plain-data? samples))
        {:samples-by-qn samples}
        {}))))

(defn- trusted-verification-options [deps]
  (if (map? (:verification-policy deps))
    (select-keys (:verification-policy deps) [:epsilon :skip-qns])
    {}))

(defn- apply-options [params ctx deps prepared]
  (merge
   (caller-verification-options params)
   (trusted-verification-options deps)
   {:scope (:scope prepared)
    :preview? false
    :allowed-new-edges (get-in ctx [:delta :allowed-new-edges])
    :verify-load? true
    :rollback-on-load-fail? true
    :required-tier (:required-tier ctx)
    :required-facets (:required-facets ctx)
    :certificate (get-in ctx [:pre :certificate])
    :post-verify (post-verify-callback ctx deps)}))

(defn- crystallize-applied
  "Remember an `:applied` envelope through the injected `:crystallize-fn`
   port. The apply has already happened, so the record is a side effect that
   can never change its outcome: a missing port is skipped and a throwing one
   is reported as `:failed`, both as data under `:crystallized`."
  [envelope scope deps]
  (let [f (:crystallize-fn deps)]
    (assoc envelope :crystallized
           (if-not (fn? (if (var? f) (deref f) f))
             {:status :skipped :reason :no-crystallize-port}
             (try
               (f envelope scope)
               (catch Throwable t
                 {:status :failed
                  :error (or (ex-message t) (str (class t)))}))))))

(defn- action-plan-preview [{:keys [params selection delta]}]
  {:command command-name
   :status :preview
   :preview? true
   :formula (:formula delta)
   :selection (dissoc selection :bindings :facts)
   :action-plan (cond-> (:action-plan delta)
                  (:scope params) (assoc :scope (:scope params)))})

(defn- finish [ctx deps]
  (let [params (:params ctx)
        pre (:pre ctx)
        gate-result (invoke-result
                     :formula/gate-threw (:gate-fn deps) pre
                     {:required-tier (:required-tier ctx)
                      :required-facets (:required-facets ctx)})
        base {:command command-name
              :formula (get-in ctx [:selection :formula])
              :selection (:selection ctx)
              :registry (:registry ctx)
              :delta (:delta ctx)
              :certificate (:certificate pre)
              :facet-coverage (:facet-coverage pre)
              :requirements {:tier (:required-tier ctx)
                             :facets (:required-facets ctx)}
              :gate (gate-summary gate-result)}
        preview? (->bool (:preview? params)
                         (not (->bool (:apply? params) false)))
        apply? (and (->bool (:apply? params) false) (not preview?))]
    (cond
      (not apply?) (assoc base :status :preview :preview? true)
      (= :needs-review (get-in ctx [:selection :status]))
      (assoc base :status :refused :preview? false
             :error :formula/needs-review)
      (r/err? gate-result)
      (assoc base :status :refused :preview? false
             :error (:error gate-result) :data (result-data gate-result))
      :else
      (let [prepared (prepare-apply ctx deps)]
        (if (r/err? prepared)
          (let [data (or (result-data prepared) {})]
            (assoc base
                   :status :refused
                   :preview? false
                   :stage (:stage data)
                   :error (:error prepared)
                   :data (dissoc data :stage)))
          (let [apply-context (:ok prepared)
                res (invoke-result :formula/apply-threw
                                   (:apply-fn deps)
                                   (:patch apply-context)
                                   (apply-options params ctx deps
                                                  apply-context))]
            (if (r/err? res)
              (assoc base :status :apply-failed :preview? false
                     :error (:error res) :data (result-data res))
              (crystallize-applied
               (assoc base :status :applied :preview? false
                      :apply (:ok res))
               (:scope apply-context)
               deps))))))))

(defn run-formula
  "Return a formula orchestration envelope as data.

   Explicit request: `:formula`, `:mode`, `:bindings`, optional `:facts`.
   Selection request: `:smell`, optional numeric `:threshold`.
   Mutation requires `:apply? true`, `:preview? false`, a greenfield delta,
   and a passing gate."
  ([params] (run-formula params {}))
  ([raw-params injected-deps]
   (let [normalized (common/normalize-params raw-params)
         validated (validate-input-params normalized)
         decoded (if (r/err? validated)
                   validated
                   (decode-input-params (:ok validated)))
         trusted (if (r/err? decoded)
                   decoded
                   (validate-decoded-input (:ok decoded)))]
     (if (r/err? trusted)
       (response-error trusted)
       (let [params (:ok trusted)
             deps (merge default-deps injected-deps)
             load-result (invoke-result :formula/registry-load-failed
                                        (:load-formulas! deps))]
         (if (r/err? load-result)
           (response-error (stage-error :registry load-result))
           (let [sel-result (invoke-result :formula/select-threw
                                           selection params deps)]
             (if (r/err? sel-result)
               (response-error (stage-error :select sel-result))
               (let [{:keys [sel vouched]} (:ok sel-result)
                     registry-summary (:ok load-result)
                     trusted-selection
                     (validate-selection-facts (:facts sel) vouched)]
                 (cond
                   (terminal-selection? sel)
                   (selection-response sel registry-summary)

                   (r/err? trusted-selection)
                   (response-error trusted-selection)

                   (and (executable-apply? params)
                        (not= :greenfield (:mode sel)))
                   (response-error
                    (r/err :formula/untrusted-executable-mode
                           {:stage :input
                            :mode (:mode sel)
                            :reason
                            "executable apply is greenfield-only until trusted Carto provenance"}))

                   :else
                   (let [built (build-plan
                                {:params params
                                 :selection sel
                                 :registry registry-summary}
                                deps)]
                     (if (r/err? built)
                       (response-error built)
                       (let [ctx (:ok built)]
                         (if (get-in ctx [:delta :action-plan])
                           (action-plan-preview ctx)
                           (finish ctx (or (:certifier-deps ctx) deps))))))))))))))))

(def ^:private authoring-actions
  #{"list" "get" "add"})

(defn- authoring-action
  "The authoring action a request names (list|get|add), or nil for the
   plan/certify pipeline."
  [params]
  (let [a (some-> (or (:action params) (get params "action")) name)]
    (authoring-actions a)))

(defn pending-file-name
  "File name of a pending authored formula: its id without the leading colon,
   a namespace separator spelled `__`."
  [id]
  (str (str/replace (subs (str id) 1) "/" "__") ".edn"))

(defn- default-write-pending
  "Write `edn-source` to <project-dir>/.carto/formulas-pending/<id>.edn and
   return the absolute path. Never writes under resources/: a reviewer moves
   the file there."
  [project-dir id edn-source]
  (let [f (io/file project-dir ".carto" "formulas-pending"
                   (pending-file-name id))]
    (io/make-parents f)
    (spit f edn-source)
    (.getPath f)))

(def ^:private default-authoring-deps
  {:load-formulas! #'registry/load-edn-formulas!
   :list-formulas #'registry/list-formulas
   :get-formula #'registry/get-formula
   :authored-formulas #'registry/authored-formulas
   :parse-entry #'registry/parse-entry
   :register-authored! #'registry/register-authored!
   :resolve-scope-fn #'default-resolve-apply-scope
   :write-pending-fn #'default-write-pending})

(defn- authoring-envelope [action body]
  (merge {:command command-name :action (keyword action)} body))

(defn- authoring-add [params deps]
  (let [source (:edn params)
        parsed (if (and (string? source) (not (str/blank? source)))
                 (invoke-result :formula/parse-threw (:parse-entry deps) source)
                 (r/err :formula/edn-required
                        {:reason "add needs :edn, the formula entry as EDN source text"}))]
    (if (r/err? parsed)
      (response-error (stage-error :parse parsed))
      (let [entry (:ok parsed)
            id (:formula/id entry)
            authored ((:authored-formulas deps))]
        (if (and ((:get-formula deps) id) (not (contains? authored id)))
          (response-error
           (r/err :formula/id-conflict
                  {:stage :register
                   :formula/id id
                   :reason "a shipped formula already owns this id"}))
          (let [scope ((:resolve-scope-fn deps) (:scope params))]
            (if (r/err? scope)
              (response-error (stage-error :scope scope))
              (let [written (invoke-result
                             :formula/pending-write-failed
                             (:write-pending-fn deps)
                             (get-in scope [:ok :project-dir]) id source)]
                (if (r/err? written)
                  (response-error (stage-error :pending written))
                  (let [path (:ok written)]
                    ((:register-authored! deps) entry path)
                    (authoring-envelope
                     "add"
                     {:status :registered
                      :formula/id id
                      :proof-status :unproven
                      :pending-file path
                      :review "move the pending file under resources/carto/formulas/ to consolidate it"})))))))))))

(defn run-authoring
  "Formula authoring envelope as data. :action list | get | add.

   list -> every registered id with its proof status (:shipped or :unproven).
   get  -> one registered entry by :formula id.
   add  -> parse :edn through registry/parse-entry (its refusals come back as
           :error), register the entry as :unproven and write it to the
           project's .carto/formulas-pending/ for review."
  ([params] (run-authoring params {}))
  ([raw-params injected-deps]
   (let [normalized (common/normalize-params raw-params)
         validated (validate-input-params normalized)]
     (if (r/err? validated)
       (response-error validated)
       (let [params (:ok validated)
             action (authoring-action params)
             deps (merge default-authoring-deps injected-deps)
             load-result (invoke-result :formula/registry-load-failed
                                        (:load-formulas! deps))]
         (if (r/err? load-result)
           (response-error (stage-error :registry load-result))
           (case action
             "list"
             (let [authored ((:authored-formulas deps))]
               (authoring-envelope
                "list"
                {:status :ok
                 :formulas (mapv (fn [id]
                                   {:formula/id id
                                    :proof-status (get-in authored [id :proof-status]
                                                          :shipped)})
                                 ((:list-formulas deps)))}))

             "get"
             (let [id (->keyword (:formula params))
                   entry (when id ((:get-formula deps) id))]
               (if entry
                 (authoring-envelope
                  "get"
                  {:status :ok
                   :formula/id id
                   :proof-status (get-in ((:authored-formulas deps)) [id :proof-status]
                                         :shipped)
                   :entry entry})
                 (response-error
                  (r/err :formula/not-found {:stage :lookup :formula id}))))

             "add"
             (authoring-add params deps))))))))

(defn- error-hint
  "The next step for an error ENVELOPE, whose :error stays a stable keyword
   code; nil for a non-error envelope."
  [{:keys [status error data]}]
  (when (= :error (keyword (name (or status ""))))
    (case error
      :formula/missing-selector
      (str "Name what to plan: pass :formula (an id from action list) with "
           ":bindings, or :smell for rule-chain selection.")
      :formula/unexpected-params
      (str "Drop the params formula does not read (" (pr-str (vec (:unexpected data)))
           "); describe :of formula lists the accepted ones.")
      :formula/not-found
      "Pass :formula, one of the ids action list answers."
      (str "Check the request against describe :of formula and pass the "
           "params the :stage above names."))))

(defn handle-formula
  "MCP text wrapper. The second arity is the dependency-injection seam.
   A request naming an authoring :action (list|get|add) goes to
   `run-authoring`; every other request runs the plan/certify pipeline.
   An error envelope keeps its keyword :error and gains a :hint naming the
   next step (`error-hint`)."
  ([params] (handle-formula params {}))
  ([params deps]
   (let [envelope (if (authoring-action (common/normalize-params params))
                    (run-authoring params deps)
                    (run-formula params deps))
         hint     (when (map? envelope) (error-hint envelope))]
     (common/text-result (cond-> envelope hint (assoc :hint hint))))))