;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.refactor-tx-gate-trifecta-test
  "refactor-tx honours the iso-gate opt-out the schema documents for rewrite:
   `:skip-verify? true` or `:verify? false` (kebab or snake, boolean or
   string) reach `apply-patch!`. Before this, refactor-tx normalised neither,
   so the gate ran on intended new edges.

   Schema, property and mutation checks over the pure flag normaliser, plus
   the apply-options projection that hands the gate to `apply-patch!`."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.handlers.refactor-tx :as rtx]))

;; Each case carries the gate it must produce under ::expect; the normaliser
;; ignores keys it does not read, so the expectation rides in the input.
(def ^:private cases
  [{::expect {}}
   {:skip-verify? true ::expect {:skip-verify? true}}
   {:skip_verify? "true" ::expect {:skip-verify? true}}
   {:verify? false ::expect {:verify? false}}
   {:verify_ "false" ::expect {:verify? false}}
   {:skip-verify? false ::expect {}}
   {:verify? true ::expect {}}
   {:preview? true :skip-verify? true ::expect {:skip-verify? true}}])

(def ^:private Case (into [:enum] cases))

(defn tx-flags
  "Public handle on the private normaliser, for the trifecta macro."
  [params]
  (#'rtx/refactor-tx-flags params))

(defn- gate-law
  "The normalised :gate is exactly the opt-out the caller asked for."
  [in out]
  (= (::expect in) (:gate out)))

(hst/deftrifecta-from-schema refactor-tx-gate-contract
  #'tx-flags
  {:in Case
   :out :map
   :rel gate-law
   :contract true
   :num-tests 40
   :seed 0
   :n-cases 8})

(deftest apply-options-forwards-the-gate
  (let [flags->opts (fn [params]
                      (#'rtx/apply-options "pid" (tx-flags params) [] []))]
    (testing "skip-verify? reaches apply-patch! options"
      (is (= {:scope "pid" :skip-verify? true}
             (flags->opts {:skip-verify? true}))))
    (testing "verify? false reaches apply-patch! options"
      (is (= {:scope "pid" :verify? false}
             (flags->opts {:verify_ "false"}))))
    (testing "absent flags leave the gate on"
      (is (= {:scope "pid"} (flags->opts {}))))))
