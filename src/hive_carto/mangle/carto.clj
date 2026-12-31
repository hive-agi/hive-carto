(ns hive-carto.mangle.carto
  "Adapter from Carto topology/portability facts to the pure mangler."
  (:require [hive-carto.artisan.carto.read.callers :as callers]
            [hive-carto.artisan.carto.recipes.rename :as rename]
            [hive-carto.cartography.detectors.portability-frontier :as frontier]
            [hive-carto.carto-editing.write-diff :as write-diff]
            [hive-carto.mangle.kernel :as kernel]))

(defn- short-name [qn]
  (subs qn (inc (.lastIndexOf ^String qn "/"))))

(defn- namespace-name [qn]
  (subs qn 0 (.lastIndexOf ^String qn "/")))

(defn portable-qns
  "Kernel qns whose entire Carto callee closure is effect/host free."
  [{:kernel/keys [qns in-scope callee-idx]
    :carto/keys [effect-map interop-map]}]
  (into #{}
        (keep (fn [qn]
                (let [verdict (frontier/classify
                               {:qn qn
                                :callee-idx callee-idx
                                :effect-map effect-map
                                :interop-map interop-map
                                :in-scope in-scope})]
                  (when (:portable? verdict) qn))))
        qns))

(defn plan
  "Build a mangle plan after deriving portability from Carto, not caller claims."
  [{:keys [kernel/qns kernel/private-qns kernel/in-scope kernel/callee-idx
           kernel/reserved-names
           mint/customer-id mint/coordinate mint/version mint/server-key]
    :as facts}]
  (kernel/plan
   {:kernel/qns qns
    :kernel/private-qns private-qns
    :kernel/in-scope in-scope
    :kernel/callee-idx callee-idx
    :kernel/portable-qns (portable-qns facts)
    :kernel/reserved-names reserved-names
    :mint/customer-id customer-id
    :mint/coordinate coordinate
    :mint/version version
    :mint/server-key server-key}))

(defn rewrite-source
  "One Carto AST rewrite over source for every entry in rename-map.

   Strings/comments remain data; symbol tokens, including generated record/type
   constructors, move together through Carto's proven rename recipe."
  [source rename-map]
  (reduce (fn [text [qn new-name]]
            (rename/rename-all-in-text text (short-name qn) new-name
                                       (namespace-name qn)))
          source
          rename-map))

(defn replacement-ops
  "Atomic refactor-tx operations for already-resolved qn -> form-text.

   Every affected form is rewritten once with the complete permutation, so two
   kernel renames touching the same caller cannot overwrite each other."
  [qn->form-text mangle-plan]
  (when-not (= :ready (:mangle/status mangle-plan))
    (throw (ex-info "cannot rewrite a refused mangle plan"
                    {:mangle/status (:mangle/status mangle-plan)})))
  (let [rename-map (:mangle/rename-map mangle-plan)]
    (->> qn->form-text
         (sort-by key)
         (keep (fn [[qn source]]
                 (let [rewritten (rewrite-source source rename-map)]
                   (when-not (= source rewritten)
                     {:op :replace-form :qn qn :new-body rewritten}))))
         vec)))

(def ^:private production-ports
  {:callers #'callers/carto-callers
   :resolve #'write-diff/resolve-fn-name-to-location})

(defn prepare-refactor
  "Resolve every kernel definition and direct caller, then produce one atomic
   refactor-tx request. The normal refactor-tx path performs post-write Carto
   isomorphism verification; :root is intentionally never emitted because it
   disables that gate.

   The two-arity form accepts ports for deterministic tests. Any missing form
   fails closed before operations are returned."
  ([facts]
   (prepare-refactor facts production-ports))
  ([{:keys [scope kernel/qns] :as facts} {:keys [callers resolve]}]
   (when-not (and (string? scope) (not-empty scope))
     (throw (ex-info "mangle refactor requires an indexed Carto scope"
                     {:mangle/error :carto/missing-scope})))
   (let [mangle-plan (plan facts)]
     (when-not (= :ready (:mangle/status mangle-plan))
       (throw (ex-info "cannot prepare a refused mangle plan"
                       {:mangle/plan mangle-plan})))
     (let [affected-qns (into (set qns)
                              (map :qn)
                              (mapcat #(callers {:qn % :scope scope}) qns))
           locations (into (sorted-map)
                           (map (fn [qn] [qn (resolve qn scope)]))
                           affected-qns)
           unresolved (->> locations
                           (keep (fn [[qn location]]
                                   (when-not (string? (:form-text location)) qn)))
                           vec)]
       (when (seq unresolved)
         (throw (ex-info "Carto could not resolve every affected mangle form"
                         {:mangle/error :carto/unresolved-forms
                          :mangle/qns unresolved})))
       {:mangle/plan mangle-plan
        :refactor/params
        {:scope scope
         :ops (replacement-ops
               (update-vals locations :form-text)
               mangle-plan)
         :verify-load? true
         :rollback-on-load-fail? true}}))))
