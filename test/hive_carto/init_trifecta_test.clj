;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.init-trifecta-test
  "Schema-derived facets for `init`, driven by its `m/=>` contracts. The
   resolver is the addon's injected seam: the contract generates the three
   behaviours it distinguishes (resolves, answers nil, throws)."
  (:require [hive-addon.protocol :as proto]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.init :as init]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: a probe carries a load error only when unreachable.
(hst/deftrifecta-from-schema load-probe-keeps-the-cause
  init/carto-load-probe
  {:in  (cio/in #'init/carto-load-probe 1)
   :out (cio/out #'init/carto-load-probe 1)
   :rel (fn [_ out] (or (not (:load-error out)) (false? (:reachable? out))))
   :num-tests 100})

;; THEOREM: reachability is exactly the probe's :reachable?.
(hst/deftrifecta-from-schema reachable-agrees-with-the-probe
  init/carto-reachable?
  {:in  (cio/in #'init/carto-reachable? 1)
   :out (cio/out #'init/carto-reachable? 1)
   :rel (fn [[f] out] (= out (:reachable? (init/carto-load-probe f))))
   :num-tests 100})

(deftest-golden addon-lifecycle-over-an-absent-entry-point
  "test/golden/hive-carto/init-addon-absent.edn"
  (let [a (init/make-addon {:resolve-fn (constantly nil)})
        b (init/make-addon {:resolve-fn (fn [_] (throw (ex-info "compile break" {})))})]
    {:id          (proto/addon-id a)
     :caps        (vec (sort (proto/capabilities a)))
     :init-absent (proto/initialize! a {})
     :init-broken (proto/initialize! b {})
     :health      (proto/health b)
     :tools       (proto/tools a)}))
