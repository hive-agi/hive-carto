;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.wave-recife-test
  "TLA+-style model check of the wave partitioner's LAYER-STABILITY guarantee:
   applying namespaces wave-by-wave (innermost tier first, as partition-waves
   orders them) never applies a namespace before ALL its intra-set dependencies
   are already applied. If partition-waves ever mis-ordered a stratum, the
   deps-applied-before-ns invariant would be violated on some reachable state."
  (:require [clojure.test :refer [deftest is]]
            [hive-recife.core :as model-check]
            [recife.core :as r]
            [recife.helpers :as rh]
            [hive-carto.relocate.core.wave :as wave]))

(def ^:private graph
  {"a" {"b" 1 "c" 1} "b" {"d" 1} "c" {"d" 1} "d" {}})

(def ^:private deps
  (into {} (map (fn [[k v]] [k (set (keys v))])) graph))

(def ^:private tiers  (:waves (wave/partition-waves graph)))
(def ^:private max-tier (apply max (vals tiers)))

(def ^:private initial-state
  {::wave 0 ::applied #{} ::tick false})

;; :advance applies the current wave innermost-first; :tick is a perpetual
;; always-enabled step so the terminal (all-applied) state is not a sink — TLC
;; flags a sink as a deadlock, which would mask the real invariant check.
(r/defproc apply-waves
  {:procs #{:applier}
   :local {:pc ::step}}
  {[::step {:action #{:advance :tick}}]
   (fn [{:keys [action] :as db}]
     (case action
       :advance (if (<= (::wave db) max-tier)
                  (let [this (into #{} (comp (filter (fn [[_ t]] (= t (::wave db)))) (map key)) tiers)]
                    (-> db (update ::applied into this) (update ::wave inc)))
                  db)
       :tick    (update db ::tick not)))})

(rh/definvariant deps-applied-before-ns
  [db]
  (every? (fn [n] (every? (::applied db) (get deps n)))
          (::applied db)))

(defn- wave-spec []
  {:name       ::apply-waves
   :init-state initial-state
   :components [apply-waves deps-applied-before-ns]
   :safety     ["deps-applied-before-ns"]
   :liveness   []})

(deftest wave-order-is-a-sound-stratification
  (let [result (model-check/check! (wave-spec))]
    (is (= :ok (:status result)) (pr-str result))))
