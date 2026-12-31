;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.contracts-provider-trifecta-test
  "Golden over `register-providers!`: idempotent, and yields to a provider
   that is already registered. Port: hive-contracts.registry, satisfied by
   the real hive-shape provider (no stub needed: it is pure source parsing).

   Whether the FIRST call installs depends on what ran earlier in the JVM, so
   the golden records only that it answered one of its two legal values; the
   second call is always the yield."
  (:require [hive-contracts.registry :as reg]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.contracts-provider :as cp]))

(deftest-golden register-providers-yields-to-an-installed-provider
  "test/golden/hive-carto/contracts-provider-register.edn"
  (let [first-call  (cp/register-providers!)
        second-call (cp/register-providers!)]
    {:first-call-legal? (contains? #{#{} #{:IStructural}} first-call)
     :registered?       (reg/registered? :IStructural)
     :second-call       second-call
     :parses            (reg/parse-qn "a.b/c")}))
