;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.edges
  "Edges-fn registry: :hive.formula.edges/* keyword -> pure fn computing
   the allowed-new-edges a planned delta may introduce. The keyword
   indirection keeps EDN formulas zero-eval."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-dsl.result :as r]))

(defonce edges-fns
  (atom {}))

(defn register!
  "Register edges fn `f` under keyword `k`. Returns `k`."
  [k f]
  (swap! edges-fns assoc k f)
  k)

(defn known?
  "True iff `k` has a registered edges-fn."
  [k]
  (contains? @edges-fns k))

(m/=> known? [:=> [:cat :any] :boolean])

(defn edges-for
  "Run the edges-fn under `k` against ctx {:names :renders :rewrites}.
   r/ok [{:from :to}] | r/err :formula/unknown-edges-fn."
  [k ctx]
  (if-let [f (get @edges-fns k)]
    (r/ok (vec (f ctx)))
    (r/err :formula/unknown-edges-fn {:edges-fn k})))

(defn family-edges
  "Require-derived edges of freshly created nses restricted to the base-ns
   family, plus rewrite-target -> port edges. Deduplicated, order-stable."
  [{:keys [names renders rewrites]}]
  (let [base (:base-ns names)
        fam? (fn [ns-str] (str/starts-with? ns-str base))]
    (->> (concat (for [{:keys [ns requires]} renders
                       req requires
                       :when (fam? (:ns req))]
                   {:from ns :to (:ns req)})
                 (map (fn [{:keys [from-ns to-ns]}]
                        {:from from-ns :to to-ns})
                      rewrites))
         distinct
         vec)))

(m/=> family-edges
  [:=> [:cat :map] [:vector [:map [:from :string] [:to :string]]]])

(def registered-edges-fns
  "The edges-fn keys this ns registers."
  [(register! :hive.formula.edges/dip-port family-edges)
   (register! :hive.formula.edges/multi-dispatch family-edges)
   (register! :hive.formula.edges/multi-default family-edges)
   (register! :hive.formula.edges/effect-boundary family-edges)
   (register! :hive.formula.edges/narrow-visibility family-edges)
   (register! :hive.formula.edges/repair-schema-arity family-edges)
   (register! :hive.formula.edges/implement-protocol-methods family-edges)
   (register! :hive.formula.edges/remove-dead-form family-edges)
   (register! :hive.formula.edges/remove-orphaned-schema family-edges)
   (register! :hive.formula.edges/inline-into-caller family-edges)
   (register! :hive.formula.edges/relocate-to-caller-ns family-edges)
   (register! :hive.formula.edges/adt-sum family-edges)])
