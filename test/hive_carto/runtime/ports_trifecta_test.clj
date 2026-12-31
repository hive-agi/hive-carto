;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.runtime.ports-trifecta-test
  "Schema-derived facets for the runtime port boundary, driven by the
   `m/=>` contracts in `runtime.ports`. Every test that installs ports
   restores the prior map through `with-ports`."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: invokable? admits fns, Vars and MultiFns and nothing else; a
;; keyword, map, set or symbol (invokable data) is rejected.
(hst/deftrifecta-from-schema invokable-admits-only-collaborators
  ports/invokable?
  {:in  [:cat [:or :keyword :symbol :int :string [:map-of :keyword :int] [:set :int] :nil
               [:= {:gen/elements [inc #'clojure.core/inc print-method]} inc]]]
   :out (cio/out #'ports/invokable?)
   :rel (fn [[v] out]
          (= out (or (fn? v) (var? v) (instance? clojure.lang.MultiFn v))))
   :num-tests 200})

;; THEOREM: with no ports installed, invoke-or answers its fallback and
;; available? answers false for every key.
(hst/deftrifecta-from-schema invoke-or-falls-back-when-absent
  ports/invoke-or
  {:in  (cio/in #'ports/invoke-or)
   :out (cio/out #'ports/invoke-or)
   :rel (fn [[k fallback & _] out]
          (or (some? (ports/port k)) (= fallback out)))
   ;; :out is :any (an adapter answers anything), so no schema mutant exists;
   ;; `invoke-or-ignores-the-fallback-when-installed` kills the mutant instead.
   :mutation false
   :num-tests 100})

(deftest invoke-or-ignores-the-fallback-when-installed
  (ports/with-ports {:kg/query (fn [& args] (vec args))}
    (is (= [1 2] (ports/invoke-or :kg/query :fb 1 2)))
    (is (= :fb (ports/invoke-or :memory/store :fb 1 2)))))

(deftest-golden port-lifecycle
  "test/golden/hive-carto/runtime-ports-lifecycle.edn"
  (ports/with-ports {}
    (let [empty-status (ports/status)
          bad          (ports/install! {:kg/query :not-a-fn})
          good         (ports/install! {:kg/query (fn [slot q] [slot q])
                                        :kg/infer-scope #'clojure.core/identity})
          available    (mapv ports/available? [:kg/query :kg/infer-scope :memory/store])
          invoked      (ports/invoke! :kg/query :carto [:find])
          invoked-or   [(ports/invoke-or :kg/infer-scope :fb "p") (ports/invoke-or :memory/store :fb)]
          missing      (try (ports/invoke! :memory/store)
                            (catch clojure.lang.ExceptionInfo e (:error (ex-data e))))
          status       (ports/status)
          after-clear  (do (ports/clear!) (ports/snapshot))]
      {:empty       empty-status
       :bad         [(:error bad) (map? (:explanation bad))]
       :good?       (contains? good :ok)
       :available   available
       :invoke      invoked
       :invoke-or   invoked-or
       :missing     missing
       :status      status
       :after-clear after-clear})))

(deftest with-ports-restores-the-prior-map
  (let [before (ports/snapshot)]
    (ports/with-ports {:kg/query (fn [& _] :x)}
      (is (= :x (ports/invoke! :kg/query))))
    (is (= before (ports/snapshot)))))
