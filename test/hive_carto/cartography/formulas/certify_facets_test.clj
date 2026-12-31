;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.certify-facets-test
  "hive-test facets for formula certificate assembly `formulas.certify`:
   properties over its folds (`aggregate-ladders`, `facet-statuses`) and
   role caps (`active-roles`, `role-cap-assessment`, `apply-role-cap`), a
   golden over fixed certify / gate inputs, and mutation witnesses for the
   fail-closed fold. `certify-test` keeps the scenario cases. Every input is
   plain data; no path is resolved against the host."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-test.mutation :refer [deftest-mutations]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.cartography.formulas.certify :as subject]
            [hive-carto.cartography.verify.certificate :as certificate]))

(def ^:private gen-status (gen/elements [:ok :skip :fail]))
(def ^:private gen-key (gen/elements [:structural :malli :typed :generative :kondo :model-check]))
(def ^:private gen-report
  (gen/let [k gen-key s gen-status] {:rung 1 :key k :status s :target 'demo :details {}}))
(def ^:private gen-ladders (gen/vector (gen/hash-map :reports (gen/vector gen-report 0 4)) 0 4))

(def ^:private rank {:ok 0 :skip 1 :fail 2})

(defn- worst [statuses] (when (seq statuses) (apply max-key rank statuses)))

;; PROPERTY: facet-statuses folds every reported key to its WORST status
;; (fail beats skip beats ok), regardless of report order.
(defspec facet-statuses-is-the-worst-per-key 300
  (prop/for-all [ladders gen-ladders]
    (let [reports (mapcat :reports ladders)
          expected (into {} (for [[k rs] (group-by :key reports)] [k (worst (map :status rs))]))]
      (and (= expected (subject/facet-statuses ladders))
           (= expected (subject/facet-statuses (reverse ladders)))))))

(def ^:private tier-keys #{:structural :malli :typed :generative :proof})

(defn- within-target
  "One ladder (one target): a :fail stands, else any clean run is :ok, else :skip."
  [statuses]
  (cond (some #{:fail} statuses) :fail (some #{:ok} statuses) :ok :else :skip))

;; PROPERTY: aggregate-ladders carries only tier keys; within a target a clean
;; run answers a skip, across targets the worst target wins (fail > skip > ok),
;; so a :fail anywhere is never promoted.
(defspec aggregate-ladders-is-fail-closed 300
  (prop/for-all [ladders gen-ladders]
    (let [out (subject/aggregate-ladders ladders)
          per-target (for [l ladders]
                       (into {} (for [[k rs] (group-by :key (:reports l)) :when (tier-keys k)]
                                  [k (within-target (map :status rs))])))
          expected (apply merge-with (fn [a b] (worst [a b])) {} per-target)]
      (and (every? tier-keys (keys out))
           (= expected out)))))

(def ^:private gen-tier (gen/elements [:none :structural :malli :typed :generative :proof]))
(def ^:private gen-role (gen/elements [:adapter :port :core :test]))

;; PROPERTY: the effective role cap is the weakest cap of the ACTIVE roles,
;; and apply-role-cap never raises a certificate's tier.
(defspec role-cap-is-the-weakest-active-cap 300
  (prop/for-all [caps (gen/map gen-role gen-tier {:max-elements 4})
                 ops (gen/vector (gen/let [r (gen/one-of [(gen/return nil) gen-role])
                                           op (gen/elements [:create-ns :noop :edit])]
                                   (cond-> {:op op :slot :s} r (assoc :role r)))
                                 0 4)
                 tier gen-tier]
    (let [entry {:certify {:per-role-cap caps} :blueprint {:nses [{:slot :s :role :core}]}}
          delta {:ops ops}
          {:keys [active applied effective] :as rc} (subject/role-cap-assessment entry delta)
          capped (subject/apply-role-cap {:tier tier :evidence {}} rc)]
      (and (= active (subject/active-roles entry delta))
           (= applied (select-keys caps active))
           (if (seq applied)
             (every? #(<= (certificate/tier-rank effective) (certificate/tier-rank %)) (vals applied))
             (nil? effective))
           (<= (certificate/tier-rank (:tier capped)) (certificate/tier-rank tier))
           (= rc (get-in capped [:evidence :role-cap]))))))

;; PROPERTY: noop ops never make a role active; an op with no role falls back
;; to its slot's role.
(defspec active-roles-skip-noops 200
  (prop/for-all [ops (gen/vector (gen/hash-map :op (gen/elements [:noop :create-ns]) :slot (gen/return :s)) 0 5)]
    (= (if (some #(not= :noop (:op %)) ops) #{:core} #{})
       (subject/active-roles {:blueprint {:nses [{:slot :s :role :core}]}} {:ops ops}))))

(def ^:private entry
  {:formula/id :golden/formula
   :obligations #{}
   :blueprint {:nses [{:slot :adapter :role :adapter}]}
   :certify {:required-tier :structural :post-tier :malli
             :per-role-cap {:adapter :malli}}})

(def ^:private delta
  {:ops [{:op :create-ns :slot :adapter}] :obligation-audit {:allowed #{} :rejected #{}}})

(def ^:private replace-patch
  (patch/carto-patch :patch/replace-form
                     {:qn "demo.core/f" :file "src/demo/core.clj" :new-body "(defn f [] 1)"}))

(defn- report [k s] {:rung 1 :key k :status s :target 'demo :details {}})

(defn- projection [out]
  (let [c (:certificate out)]
    {:tier (:tier c) :verdict (:verdict c)
     :statuses (into (sorted-map) (:statuses out))
     :facet-statuses (into (sorted-map) (:facet-statuses out))
     :role-cap (:role-cap out)
     :identity? (:identity? out)
     :pre (select-keys (subject/gate-pre out) [:pass? :required-tier :reason])
     :post (select-keys (subject/gate-post out) [:pass? :required-tier :reason])}))

(deftest-golden certify-fixed-inputs
  "test/golden/carto/formula-certify-fixed-inputs.edn"
  {:changed-qns (into (sorted-set) (subject/changed-qns replace-patch))
   :passing (projection (subject/certify {:entry entry :delta delta :patch replace-patch
                                          :ladders [{:reports [(report :structural :ok)
                                                               (report :malli :ok)
                                                               (report :typed :ok)]}]}))
   :one-fail (projection (subject/certify {:entry entry :delta delta :patch replace-patch
                                           :ladders [{:reports [(report :structural :ok)]}
                                                     {:reports [(report :kondo :fail)]}]}))
   :identity (projection (subject/certify {:entry entry :delta {:ops []} :patch patch/empty-patch}))})

(defn- fold-check []
  (is (= {:structural :ok :malli :fail}
         (subject/aggregate-ladders [{:reports [(report :structural :ok) (report :malli :ok)]}
                                     {:reports [(report :malli :fail)]}])))
  (is (= {:malli :skip}
         (subject/aggregate-ladders [{:reports [(report :malli :skip)]}
                                     {:reports [(report :malli :ok)]}])) "a skip on any target sticks")
  (is (= {} (subject/aggregate-ladders nil))))

(deftest-mutations aggregate-ladders-mutants-caught
  hive-carto.cartography.formulas.certify/aggregate-ladders
  [["last-write-wins" (fn [ls] (reduce merge {} (map (fn [l] (into {} (map (juxt :key :status)) (:reports l))) ls)))]
   ["first-only"      (fn [ls] (if (seq ls) (into {} (map (juxt :key :status)) (:reports (first ls))) {}))]
   ["drops-all"       (fn [_] {})]]
  fold-check)

(defn- facet-check []
  (is (= {:kondo :fail :malli :skip}
         (subject/facet-statuses [{:reports [(report :kondo :fail) (report :malli :ok)]}
                                  {:reports [(report :kondo :ok) (report :malli :skip)]}]))))

(deftest-mutations facet-statuses-mutants-caught
  hive-carto.cartography.formulas.certify/facet-statuses
  [["last-write-wins" (fn [ls] (into {} (map (juxt :key :status)) (mapcat :reports ls)))]
   ["tiers-only"      (fn [ls] (select-keys (into {} (map (juxt :key :status)) (mapcat :reports ls)) [:malli]))]]
  facet-check)

(deftest changed-qns-anchors
  (is (= #{"demo.core/f"} (subject/changed-qns replace-patch)))
  (is (= #{} (subject/changed-qns patch/empty-patch)))
  (is (subject/identity-patch? patch/empty-patch))
  (is (not (subject/identity-patch? replace-patch))))
