;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.infer-trifecta-test
  "Schema-derived facets for `infer`, driven by its `m/=>` contracts."
  (:require [hive-dsl.result :as r]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.infer :as infer]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: inference abstains on no calls, and otherwise counts every call
;; as a sample.
(hst/deftrifecta-from-schema infer-contract-counts-its-samples
  infer/infer-contract
  {:in  (cio/in #'infer/infer-contract)
   :out (cio/out #'infer/infer-contract)
   :rel (fn [[calls] out]
          (if (empty? calls)
            (= :no-calls (:reason out))
            (or (r/err? out) (= (count calls) (get-in out [:ok :infer/samples])))))
   :num-tests 100})

;; THEOREM: the gate partitions its vars: every var is allowed or refused,
;; never both, and the allowed keep their input order.
(hst/deftrifecta-from-schema gate-vars-partitions
  infer/gate-vars
  {:in  (cio/in #'infer/gate-vars 1)
   :out (cio/out #'infer/gate-vars 1)
   :rel (fn [[vars _] out]
          (let [allowed (:purity/allowed out)
                refused (set (keys (:purity/refused out)))]
            (and (= allowed (filterv (set allowed) vars))
                 (every? #(or (some #{%} allowed) (refused (infer/var->qn %))) vars))))
   :num-tests 100})

;; THEOREM: every inferred qn becomes either an Action or an abstention.
(hst/deftrifecta-from-schema infer-actions-accounts-for-every-qn
  infer/infer-actions
  {:in  (cio/in #'infer/infer-actions)
   :out (cio/out #'infer/infer-actions)
   :rel (fn [[by-qn] out]
          (= (set (keys by-qn))
             (into (set (keys (:infer/actions out))) (keys (:infer/abstained out)))))
   :num-tests 100})
