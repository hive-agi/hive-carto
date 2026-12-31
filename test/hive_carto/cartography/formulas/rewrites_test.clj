;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.rewrites-test
  "The rewrite-strategy seam. The load-bearing claim is OCP: a brownfield
   rewrite shape the planner has never heard of is reachable by REGISTERING a
   strategy and naming it on the entry — `plan` is not edited, not even read.
   Proven by injecting a stub strategy (per the DIP-tests axiom: depend on the
   port, inject a stub, never on the concretion) and planning through it."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.formulas.rewrites :as rewrites]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; A stub strategy — the injected collaborator
;; =============================================================================

(def stub-key :hive.formula.rewrite/stub-annotate)

(def stub-strategy
  "Marks each target with an annotation op instead of delegating. Deliberately
   NOTHING like delegate-to-multi: no port ns, no alias, no defn rewrite — so a
   plan that produces its ops can only have gone through the registry."
  {:enrich  (fn [{:keys [bindings]}] (r/ok (assoc bindings :stub/enriched? true)))
   :rewrite (fn [{:keys [rewrite form bindings]}]
              (r/ok {:ops   [{:op :rewrite-form :qn (:qn rewrite)
                              :file (:file form)
                              :source (str ";; annotated enriched="
                                           (boolean (:stub/enriched? bindings))
                                           "\n" (:source form))}]
                     :edges []}))})

(def no-enrich-key :hive.formula.rewrite/stub-no-enrich)

(def no-enrich-strategy
  "A strategy with no :enrich at all — bindings must pass through untouched."
  {:rewrite (fn [_] (r/ok {:ops [] :edges []}))})

(use-fixtures :each
  (fn [t]
    (rewrites/register! stub-key stub-strategy)
    (rewrites/register! no-enrich-key no-enrich-strategy)
    (try (t)
         (finally (rewrites/unregister! stub-key)
                  (rewrites/unregister! no-enrich-key)))))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- shipped
  [fname]
  (:ok (registry/parse-entry
        (slurp (io/resource (str "carto/formulas/" fname))))))

(def legacy-source
  (str "(defn handle-event\n"
       "  [event]\n"
       "  (case (:event/kind event)\n"
       "    :created {:ok true}\n"
       "    :deleted {:ok true}))"))

(def legacy-source-with-default
  "The same ladder, but total: every event kind gets an answer."
  (str "(defn handle-event\n"
       "  [event]\n"
       "  (case (:event/kind event)\n"
       "    :created {:ok true}\n"
       "    :deleted {:ok true}\n"
       "    {:ok false}))"))

(def facts
  {:nses  #{"acme.events.legacy"}
   :forms {"acme.events.legacy/handle-event"
           {:file   "src/acme/events/legacy.clj"
            :source legacy-source
            :args   '[event]}}})

(def bindings
  {:base-ns "acme.events" :base-path "acme/events"
   :multi-name 'handle-event :dispatch-key :event/kind
   :in-schema [:map [:event/kind :keyword]] :out-schema [:map [:ok :boolean]]
   :variants [{:key :created} {:key :deleted}]
   :value-objects {:acme.events/kind :keyword}
   :rewrites [{:qn "acme.events.legacy/handle-event"}]})

(defn- plan-with
  "Plan the multi-dispatch blueprint under `rewrite-fn`."
  [rewrite-fn]
  (plan/plan (assoc (shipped "multi_dispatch.edn") :rewrite-fn rewrite-fn)
             {:bindings bindings :mode :brownfield :facts facts}))

;; =============================================================================
;; r1 — the seam: a strategy the planner never heard of drives the rewrite
;; =============================================================================

(deftest injected-strategy-drives-the-rewrite
  (let [res (plan-with stub-key)
        delta (:ok res)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (let [rw (first (filter #(= :rewrite-form (:op %)) (:ops delta)))]
      (testing "the stub's op shape, not delegate-to-multi's"
        (is (some? rw))
        (is (str/starts-with? (:source rw) ";; annotated enriched=true"))
        (is (not (str/includes? (:source rw) "multi/handle-event")))
        (is (empty? (filter #(and (= :add-require (:op %))
                                  (= "src/acme/events/legacy.clj" (:file %)))
                            (:ops delta))))))
    (testing "the strategy contributes no edges, so none are allowed"
      (is (not-any? #(= "acme.events.legacy" (:from %))
                    (:allowed-new-edges delta))))))

(deftest shipped-strategy-still-delegates
  (testing "extracting the behaviour did not change it"
    (let [delta (:ok (plan-with :hive.formula.rewrite/delegate-to-multi))
          rw (first (filter #(= :rewrite-form (:op %)) (:ops delta)))]
      (is (str/includes? (:source rw) "multi/handle-event"))
      (is (some #(= {:op :add-require :file "src/acme/events/legacy.clj"
                     :ns "acme.events.multi" :as "multi"} %)
                (:ops delta)))
      (is (some #(= {:from "acme.events.legacy" :to "acme.events.multi"} %)
                (:allowed-new-edges delta))))))

(deftest enrich-is-optional
  (let [res (plan-with no-enrich-key)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (empty? (filter #(= :rewrite-form (:op %)) (:ops (:ok res))))
        "the stub emits no ops, and the planner invents none")))

(deftest the-ladders-default-branch-survives-the-conversion
  ;; CARTO-MULTI-DISPATCH-DROPS-DEFAULT. harvest-ladder
  ;; has always extracted :default; nothing carried it, so a `case` that answered
  ;; every dispatch value became a multi that errors on the unanticipated one.
  (let [multi-source
        (fn [facts*]
          (let [delta (:ok (plan/plan
                            (assoc (shipped "multi_dispatch.edn")
                                   :rewrite-fn :hive.formula.rewrite/delegate-to-multi)
                            {:bindings bindings :mode :brownfield :facts facts*}))]
            (:source (first (filter #(= "acme.events.multi" (:ns %))
                                    (:ops delta))))))
        total (multi-source
               (assoc-in facts
                         [:forms "acme.events.legacy/handle-event" :source]
                         legacy-source-with-default))
        partial* (multi-source facts)]
    (testing "a ladder WITH a default keeps answering the unanticipated value"
      (is (str/includes? total "{:ok false}")
          "the default branch is carried verbatim into the fallback method")
      (is (str/includes? total "[event]")
          "bound to the harvested argument")
      (is (not (str/includes? total "r/err"))
          "the error fallback is replaced, not added alongside"))
    (testing "a ladder WITHOUT one is unchanged: the open multi owns totality"
      (is (str/includes? partial* "r/err"))
      (is (not (str/includes? partial* "{:ok false}"))))))

;; =============================================================================
;; r2 — teeth
;; =============================================================================

(deftest teeth
  (testing "rewrites without a declared strategy are refused"
    (let [res (plan/plan (dissoc (shipped "multi_dispatch.edn") :rewrite-fn)
                         {:bindings bindings :mode :brownfield :facts facts})]
      (is (r/err? res))
      (is (= :formula/rewrite-unsupported (:error res)))))
  (testing "an unregistered strategy key is refused, not silently skipped"
    (let [res (plan-with :hive.formula.rewrite/nope)]
      (is (r/err? res))
      (is (= :formula/unknown-rewrite-fn (:error res)))))
  (testing "the loader refuses an entry naming an unregistered strategy"
    (let [entry (assoc (shipped "multi_dispatch.edn")
                       :rewrite-fn :hive.formula.rewrite/nope)
          res (registry/parse-entry (pr-str entry))]
      (is (r/err? res))
      (is (= :formula/unknown-rewrite-fn (:error res)))))
  (testing "a target absent from facts is the PLANNER's refusal, not a strategy's"
    (let [res (plan/plan (assoc (shipped "multi_dispatch.edn")
                                :rewrite-fn stub-key)
                         {:bindings (assoc bindings :rewrites
                                           [{:qn "acme.events.legacy/nope"}])
                          :mode :brownfield :facts facts})]
      (is (r/err? res))
      (is (= :formula/unknown-qn (:error res))))))

;; =============================================================================
;; r3 — registry surface
;; =============================================================================

(deftest registry-surface
  (is (rewrites/known? :hive.formula.rewrite/delegate-to-multi))
  (is (false? (rewrites/known? :hive.formula.rewrite/nope)))
  (testing "unregister! is the symmetric half of register!"
    (rewrites/register! ::tmp {:rewrite (fn [_] (r/ok {:ops [] :edges []}))})
    (is (rewrites/known? ::tmp))
    (rewrites/unregister! ::tmp)
    (is (false? (rewrites/known? ::tmp))))
  (testing "dispatchers refuse an unknown key rather than throwing"
    (is (= :formula/unknown-rewrite-fn
           (:error (rewrites/enrich-for ::nope {:bindings {} :facts {}}))))
    (is (= :formula/unknown-rewrite-fn
           (:error (rewrites/rewrite-for ::nope {}))))))
