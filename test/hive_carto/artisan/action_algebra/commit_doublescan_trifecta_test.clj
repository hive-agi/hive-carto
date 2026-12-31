;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.commit-doublescan-trifecta-test
  "Trifecta for CARTO-PERF-COMMIT-DOUBLESCAN.

   Subject: `commit/oracle-refreshed-kg?` — the pure decision that lets
   append-action-commit! skip its own refresh-carto-kg! when the behaviour
   oracle's verify-isomorphism leg already rescanned the touched files cleanly
   under the same explicit scope."
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.action-algebra.commit :as commit]))

(def ^:private cases
  {:ok-rescan        {:bres {:ok {:isomorphic? true :rescan {:status :ok}}} :scope "s"}
   :err-with-ok      {:bres {:error :iso/baseline-incomplete :rescan {:status :ok}} :scope "s"}
   :no-scope         {:bres {:ok {:rescan {:status :ok}}} :scope nil}
   :skipped          {:bres {:ok {:rescan {:status :skipped-by-caller}}} :scope "s"}
   :async            {:bres {:ok {:rescan {:status :async}}} :scope "s"}
   :failed           {:bres {:error :iso/index-not-refreshed :rescan {:status :failed}} :scope "s"}
   :oracle-off       {:bres nil :scope "s"}
   :no-rescan-report {:bres {:ok {:isomorphic? true}} :scope "s"}})

(defn run-oracle-refreshed
  "Dispatch a case {:bres :scope} through the pure decision."
  [{:keys [bres scope]}]
  (commit/oracle-refreshed-kg? bres scope))

(def ^:private gen-case
  (gen/fmap
   (fn [[status in-ok? scope]]
     {:bres  (if in-ok?
               {:ok {:rescan {:status status}}}
               {:error :x :rescan {:status status}})
      :scope scope})
   (gen/tuple (gen/elements [:ok :failed :async :skipped-by-caller :not-requested nil])
              gen/boolean
              (gen/elements [nil "s" "other"]))))

(defn- boolean-and-sound?
  "Property predicate (receives OUTPUT): the decision is always a boolean."
  [out]
  (boolean? out))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta oracle-refreshed-kg-contract
  hive-carto.artisan.action-algebra.commit-doublescan-trifecta-test/run-oracle-refreshed
  {:golden-path   "test/golden/action-algebra/oracle-refreshed-kg.edn"
   :cases         cases
   :gen           gen-case
   :pred          boolean-and-sound?
   :property-type :pred
   :num-tests     100
   :mutations
   [["ignore-scope"
     (fn [{:keys [bres]}]
       (= :ok (:status (or (get-in bres [:ok :rescan]) (:rescan bres)))))]
    ["always-skip-refresh" (fn [_] true)]
    ["accept-skipped-by-caller"
     (fn [{:keys [bres scope]}]
       (boolean (and scope
                     (#{:ok :skipped-by-caller}
                      (:status (or (get-in bres [:ok :rescan]) (:rescan bres)))))))]]})
