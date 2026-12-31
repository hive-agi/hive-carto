;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.plan-warnings-trifecta-test
  "Trifecta (golden + property + mutation) for the planner's domain-loss
   warning (CARTO-PLAN-SILENT-DOMAIN-LOSS). Declaring fewer :variants than the
   harvested ladder answers used to plan r/ok with an EMPTY :warnings slot;
   only the certificate's preserves-total-domain law noticed. The warning puts
   the dropped keys in the plan itself. Pure target, zero IO."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]
            [hive-carto.cartography.formulas.plan :as plan]))

(defn- variants [ks] (mapv (fn [k] {:key k}) ks))

(def ^:private ladder-keys [:digital :gift :physical :service])

(defn- warns-exactly-the-dropped?
  "The warning names exactly the harvested keys absent from :variants, and is
   absent when nothing was dropped.

   The :pred-fn facet sees the RESULT only, so this checks what the result
   itself carries: no warnings, or one warning whose :dropped keys are
   non-empty, sorted, and disjoint from its :declared keys."
  [res]
  (or (= [] res)
      (let [{:keys [warning dropped declared message]} (first res)]
        (and (= 1 (count res))
             (= :formula/ladder-branches-dropped warning)
             (seq dropped)
             (= dropped (vec (sort dropped)))
             (not-any? (set declared) dropped)
             (string? message)))))

(def ^:private gen-args
  "[harvest-keys declared-variants]: a subset of the ladder harvested, a
   possibly different subset declared."
  (gen/let [harvest  (gen/fmap #(vec (distinct %)) (gen/vector (gen/elements ladder-keys) 0 4))
            declared (gen/fmap #(vec (distinct %)) (gen/vector (gen/elements ladder-keys) 0 4))]
    [harvest (variants declared)]))

(deftrifecta domain-loss-warnings
  hive-carto.cartography.formulas.plan/domain-loss-warnings
  {:apply?        true
   :golden-path   "test/golden/formulas/plan-domain-loss-warnings.edn"
   :cases
   {:all-declared   [ladder-keys (variants ladder-keys)]
    :gift-dropped   [ladder-keys (variants [:digital :physical :service])]
    :two-dropped    [ladder-keys (variants [:digital :service])]
    :over-declared  [[:digital :physical] (variants ladder-keys)]
    :no-harvest     [nil (variants [:digital])]}
   :gen           gen-args
   :pred          warns-exactly-the-dropped?
   :property-type :pred-fn
   :num-tests     200
   :mutations
   [["never-warns"    (fn [_ _] [])]
    ["warns-declared" (fn [_ declared]
                        (let [ks (vec (sort (map :key declared)))]
                          [{:warning  :formula/ladder-branches-dropped
                            :dropped  ks
                            :declared ks
                            :message  "x"}]))]]})

(deftest a-warned-delta-still-conforms-to-the-delta-schema
  (testing ":warnings is the schema's existing optional slot, so a lossy plan still validates"
    (let [delta {:formula :multi-dispatch
                 :mode :brownfield
                 :bindings {:variants (variants [:digital])}
                 :ops []
                 :allowed-new-edges []
                 :obligation-audit {:allowed #{} :rejected #{}}
                 :harvest {:harvest-variant-keys [:digital :gift]
                           :harvest-default? false
                           :default-carried? false}
                 :warnings (plan/domain-loss-warnings [:digital :gift]
                                                      (variants [:digital]))}]
      (is (= [:gift] (:dropped (first (:warnings delta)))))
      (is (m/validate (reg/schema :hive.formula/delta) delta)
          (pr-str (m/explain (reg/schema :hive.formula/delta) delta))))))
