;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.interceptors.registry-test
  "Schema-derived facet for `registration-gap`, pure over its two ports. The
   ports are generated as stubs over a small event table (handler present or
   not, chain holding :carto-resolve or not), so every arm is reached."
  (:require [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.carto.apply.interceptors.registry :as registry]
            [hive-carto.test-support.contract-io :as cio]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]))

(def ^:private gen-ports
  (gen/fmap (fn [[handler? chain]]
              (with-meta {:registered?  (fn [ev] (and (= :file/write ev) handler?))
                          :interceptors (fn [ev] (if (= :file/write ev)
                                                   (mapv (fn [id] {:id id}) chain)
                                                   []))}
                {:handler? handler? :chain chain}))
            (gen/tuple gen/boolean
                       (gen/vector (gen/elements [:carto-resolve :carto-propagate :other]) 0 3))))

;; THEOREM: the gap is :handler without a handler, :interceptors when the
;; chain lacks :carto-resolve, and nil only when both are present.
(hst/deftrifecta-from-schema registration-gap-names-the-missing-part
  registry/registration-gap
  {:in  [:cat [:and {:gen/gen gen-ports} registry/RegistrationPorts]]
   :out (cio/out #'registry/registration-gap)
   :rel (fn [[ports] out]
          (let [{:keys [handler? chain]} (meta ports)]
            (= out (cond (not handler?) :handler
                         (not-any? #{:carto-resolve} chain) :interceptors
                         :else nil))))
   ;; Inputs carry stub fns: no canonical-EDN golden, property + mutation only.
   :num-tests 200})

;; The hive-carto-01 gate for the interceptor sub-namespaces. interceptors.clj
;; and propagation.clj (same batch) are not contracted yet; a continuation adds
;; their paths here when it contracts them.
(deftest-contract-coverage every-interceptor-subns-fn-is-contracted-or-exempt
  {:paths  ["src/hive_carto/artisan/carto/apply/interceptors"]
   :exempt {}})
