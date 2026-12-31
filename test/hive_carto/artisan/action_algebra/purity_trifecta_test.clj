;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.purity-trifecta-test
  "Schema-derived facets for `purity`, driven by its `m/=>` contracts. The
   subject-var generator draws pure, impure and opaque vars, so both the
   determined-empty and the impure-root branches are reached."
  (:require [clojure.string :as str]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.purity :as purity]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: opaque-qn? is the prefix test over the opaque namespaces.
(hst/deftrifecta-from-schema opaque-qn-is-a-prefix-test
  purity/opaque-qn?
  {:in  (cio/in #'purity/opaque-qn?)
   :out (cio/out #'purity/opaque-qn?)
   :rel (fn [[qn] out]
          (= out (boolean (some #(str/starts-with? (str qn) %) purity/opaque-ns-prefixes))))
   :num-tests 100})

;; THEOREM: an ok effect set holds only vocabulary tags; an undetermined
;; answer names the subject's qn.
(hst/deftrifecta-from-schema effect-set-is-determined-or-says-why
  purity/effect-set
  {:in  (cio/in #'purity/effect-set 1)
   :out (cio/out #'purity/effect-set 1)
   :rel (fn [[v _] out]
          (if (contains? out :ok)
            (every? #{:state :io :clock :network} (:ok out))
            (= (:qn out) (if (var? v) (purity/var-qn v) (str v)))))
   :num-tests 60
   :n-cases 4})

;; THEOREM: var-qn is "ns/name" of the var's own metadata.
(hst/deftrifecta-from-schema var-qn-reads-the-meta
  purity/var-qn
  {:in  (cio/in #'purity/var-qn)
   :out (cio/out #'purity/var-qn)
   :rel (fn [[v] out] (= out (str (symbol v))))
   :num-tests 100})
