;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.plan
  "Pure blueprint planner: diff a formula entry against carto facts under
   bindings/mode -> BlueprintDelta. Greenfield: fresh rows lower to
   :create-ns, collisions refuse. Brownfield: an existing row lowers to
   :add-require* + :insert-form when it declares `:on-exists :insert`, else
   :noop; row :move specs lower to :move-forms.

   Rewrites of EXISTING forms carry no shape here: the entry's `:rewrite-fn`
   names a registered strategy (`formulas.rewrites`) and this ns only owns the
   loop. No IO."
  (:require [clojure.string :as str]
            [hive-carto.cartography.formulas.edges :as edges]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.formulas.rewrites :as rewrites]
            [hive-carto.cartography.formulas.schema]
            [hive-dsl.result :as r]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]
            [hive-carto.cartography.formulas.laws :as flaws]))

(def ^:private result-of
  "Result shape for m/=> contracts (registry-free)."
  [:or [:map [:ok :any]] [:map [:error :qualified-keyword]]])

(def empty-facts
  "Facts of an empty scope."
  {:nses #{} :forms {}})

(def ^:private delta-schema
  (delay (reg/schema :hive.formula/delta)))

(defn- row-ctxs
  "Blueprint rows -> [row ctx] pairs, expanding ns-level :for-each per item."
  [rows ctx]
  (mapcat (fn [row]
            (if-let [coll-key (:for-each row)]
              (map (fn [item] [row (assoc ctx :adapter item)])
                   (get (:bindings ctx) coll-key))
              [[row ctx]]))
          rows))

(defn- plan-rows
  "Render each [row ctx] pair against facts -> {:ops :renders :infos} | r/err.
   Fresh ns -> :create-ns. Existing ns -> r/err :formula/ns-collision under
   :greenfield; under :brownfield -> :add-require* + :insert-form when the row
   declares `:on-exists :insert` (an empty render lowers to :noop
   :no-forms), else :noop :ns-exists."
  [pairs mode facts]
  (reduce
   (fn [acc [row rctx]]
     (let [res (emit/render-ns row rctx)]
       (if (r/err? res)
         (reduced res)
         (let [{:keys [ns file source body requires]} (:ok res)
               acc (update acc :infos conj {:row row :ns ns :file file})]
           (cond
             (not (contains? (:nses facts) ns))
             (-> acc
                 (update :ops conj {:op :create-ns :slot (:slot row)
                                    :role (:role row) :ns ns :file file
                                    :source source :requires requires})
                 (update :renders conj {:ns ns :file file :requires requires}))

             (= :greenfield mode)
             (reduced (r/err :formula/ns-collision {:ns ns :slot (:slot row)}))

             (not= :insert (:on-exists row))
             (update acc :ops conj {:op :noop :slot (:slot row)
                                    :reason :ns-exists})

             (str/blank? body)
             (update acc :ops conj {:op :noop :slot (:slot row)
                                    :reason :no-forms})

             :else
             (let [reqs (vec (remove #(= ns (:ns %)) requires))]
               (-> acc
                   (update :ops into
                           (mapv (fn [{r-ns :ns r-as :as}]
                                   (cond-> {:op :add-require :file file :ns r-ns}
                                     r-as (assoc :as r-as)))
                                 reqs))
                   (update :ops conj {:op :insert-form :slot (:slot row)
                                      :role (:role row) :ns ns :file file
                                      :source body :requires reqs})
                   (update :renders conj {:ns ns :file file
                                          :requires requires}))))))))
   {:ops [] :renders [] :infos []}
   pairs))

(defn- plan-moves
  "Row :move specs -> :move-forms ops resolved against facts. Vector | r/err."
  [infos bindings facts]
  (reduce
   (fn [acc {:keys [row ns file]}]
     (if-let [mv (:move row)]
       (let [qns (vec (get bindings (:qns mv) []))
             missing (first (remove #(get-in facts [:forms %]) qns))]
         (cond
           (empty? qns) acc
           missing (reduced (r/err :formula/unknown-qn {:qn missing}))
           :else
           (conj acc {:op :move-forms :slot (:slot row) :qns qns
                      :target-ns ns :target-file file
                      :moves (mapv (fn [qn]
                                     (let [form (get-in facts [:forms qn])]
                                       {:qn qn :file (:file form)
                                        :source (:source form)}))
                                   qns)})))
       acc))
   []
   infos))

(defn- plan-rewrites
  "Fold `rewrite-fn`'s strategy over bindings `:rewrites` ->
   {:ops [...] :edges [...]} | r/err. LOOP MECHANICS ONLY — resolve each
   target against facts (`:formula/unknown-qn` when absent) and short-circuit
   on the first refusal. What a rewrite PRODUCES is the strategy's business."
  [rewrite-fn rewrites ctx facts]
  (reduce
   (fn [acc {:keys [qn] :as rw}]
     (if-let [form (get-in facts [:forms qn])]
       (let [res (rewrites/rewrite-for rewrite-fn (assoc ctx :rewrite rw :form form))]
         (if (r/err? res)
           (reduced res)
           (-> acc
               (update :ops into (:ops (:ok res)))
               (update :edges into (:edges (:ok res))))))
       (reduced (r/err :formula/unknown-qn {:qn qn}))))
   {:ops [] :edges []}
   rewrites))

(defn- obligation-audit
  "Split entry obligations into allowed/rejected for `mode`, by the modes each
   law registers itself under."
  [obligations mode]
  (let [admits? #(flaws/admits-mode? % mode)]
    {:allowed  (into #{} (filter admits?) obligations)
     :rejected (into #{} (remove admits?) obligations)}))

(defn domain-loss-warnings
  "Harvested ladder keys + declared :variants -> delta :warnings entries.

   A ladder branch whose key is absent from the declared :variants contributes
   no method, so the rewritten construct stops answering that dispatch value.
   The certificate refuses such a delta (`:hive.formula.law/preserves-total-domain`);
   this puts the same signal in the PLAN, where a human reads the preview,
   without turning the planner into a judge: it only reports the diff.

   nil harvest keys (no ladder harvested) -> []. Pure, total."
  [harvest-variant-keys variants]
  (let [declared (into #{} (map :key) variants)
        dropped  (into [] (remove declared) (sort harvest-variant-keys))]
    (if (empty? dropped)
      []
      [{:warning  :formula/ladder-branches-dropped
        :dropped  dropped
        :declared (vec (sort declared))
        :message  (str "The harvested case ladder answers " (pr-str dropped)
                       " but :variants does not declare "
                       (if (= 1 (count dropped)) "it" "them")
                       ": the rewrite emits no method for "
                       (if (= 1 (count dropped)) "that dispatch value" "those dispatch values")
                       ", so the ladder's behaviour on "
                       (if (= 1 (count dropped)) "it" "them")
                       " is lost. Declare every ladder branch as a variant.")}])))

(defn- preview-request [entry bindings]
  (r/ok {:formula (:formula/id entry)
         :mode :brownfield
         :action-plan (:action-plan bindings)}))

(defn plan
  "Plan `entry` against bindings, mode and facts. Returns r/ok BlueprintDelta
   (or an action_plan request envelope for a preview-only entry) or r/err.
   Delegates brownfield rewrites to the registered `:rewrite-fn`."
  [entry {:keys [bindings mode facts] :or {facts empty-facts}}]
  (let [params-schema (reg/schema (:params-schema entry))
        rewrite-fn    (:rewrite-fn entry)
        rewrites      (:rewrites bindings)]
    (cond
      (not (contains? (:modes entry) mode))
      (r/err :formula/unsupported-mode {:mode mode :modes (:modes entry)})

      (not (m/validate params-schema bindings))
      (r/err :formula/invalid-params
             {:explain (m/explain params-schema bindings)})

      (and (seq rewrites) (= :greenfield mode))
      (r/err :formula/rewrite-in-greenfield {:rewrites rewrites})

      (and (seq rewrites) (nil? rewrite-fn))
      (r/err :formula/rewrite-unsupported {:formula (:formula/id entry)
                                           :mechanism (:mechanism entry)})

      (:action-plan? entry)
      (preview-request entry bindings)

      :else
      (let [enriched (if (and (seq rewrites) rewrite-fn)
                       (rewrites/enrich-for rewrite-fn {:bindings bindings
                                                        :facts facts})
                       (r/ok bindings))]
        (if (r/err? enriched)
          enriched
          (let [render-bindings (:ok enriched)
                names (emit/derive-names bindings)
                pairs (row-ctxs (get-in entry [:blueprint :nses])
                                {:bindings render-bindings :mode mode})
                rows-res (plan-rows pairs mode facts)]
            (if (r/err? rows-res)
              rows-res
              (let [{:keys [ops renders infos]} rows-res
                    moves (if (= :brownfield mode)
                            (plan-moves infos bindings facts)
                            [])]
                (if (r/err? moves)
                  moves
                  (let [ns-by-role (into {}
                                         (map (fn [{:keys [row ns]}]
                                                [(:role row) ns]))
                                         infos)
                        rw-res (if (seq rewrites)
                                 (plan-rewrites rewrite-fn rewrites
                                                {:names names
                                                 :port-ns (:port ns-by-role)
                                                 :ns-by-role ns-by-role
                                                 :bindings render-bindings}
                                                facts)
                                 {:ops [] :edges []})]
                    (if (r/err? rw-res)
                      rw-res
                      (let [edges-res (edges/edges-for
                                       (:edges-fn entry)
                                       {:names names :renders renders
                                        :rewrites (:edges rw-res)})]
                        (if (r/err? edges-res)
                          edges-res
                          (let [delta (cond-> {:formula (:formula/id entry)
                                               :mode mode
                                               :bindings bindings
                                               :ops (-> ops (into moves)
                                                        (into (:ops rw-res)))
                                               :allowed-new-edges (:ok edges-res)
                                               :obligation-audit (obligation-audit
                                                                  (:obligations entry)
                                                                  mode)}
                                        (contains? render-bindings :harvest-variant-keys)
                                        (assoc :harvest
                                               (cond-> {:harvest-variant-keys
                                                        (vec (:harvest-variant-keys render-bindings))
                                                        :harvest-default?
                                                        (boolean (:harvest-default? render-bindings))
                                                        :default-carried?
                                                        (some? (:default-body render-bindings))}
                                                 ;; What each ladder branch
                                                 ;; answered, so the law can
                                                 ;; compare the emitted methods
                                                 ;; against it, not only count them.
                                                 (contains? render-bindings :harvest-variant-bodies)
                                                 (assoc :ladder-bodies
                                                        (:harvest-variant-bodies render-bindings)
                                                        :harvest-arg
                                                        (str (:harvest-arg render-bindings)))
                                                 (:default-body render-bindings)
                                                 (assoc :ladder-default
                                                        (:default-body render-bindings))))

                                        ;; Same diff, surfaced where a human
                                        ;; reads the plan; the verdict stays
                                        ;; with the certificate's law.
                                        (seq (domain-loss-warnings
                                              (:harvest-variant-keys render-bindings)
                                              (:variants bindings)))
                                        (assoc :warnings
                                               (domain-loss-warnings
                                                (:harvest-variant-keys render-bindings)
                                                (:variants bindings))))]
                            (if (m/validate @delta-schema delta)
                              (r/ok delta)
                              (r/err :formula/invalid-delta
                                     {:explain (m/explain @delta-schema
                                                          delta)}))))))))))))))))

(m/=> plan [:=> [:cat :map :map] result-of])