;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.free-syms-trifecta-test
  "Schema-derived facets for `free-syms`, driven by its `m/=>` contracts."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.free-syms :as fs]
            [hive-carto.test-support.contract-io :as cio]))

(defn- syms-in [form]
  (into #{} (filter symbol?) (tree-seq coll? seq form)))

;; THEOREM: every free symbol appears in the form.
(hst/deftrifecta-from-schema free-syms-occur-in-the-form
  fs/free-syms
  {:in  (cio/in #'fs/free-syms)
   :out (cio/out #'fs/free-syms)
   :rel (fn [[form] out] (every? (syms-in form) out))
   :num-tests 100})

;; THEOREM: every bound symbol appears in the form, and none is also free.
(hst/deftrifecta-from-schema bound-syms-occur-and-are-not-free
  fs/bound-syms
  {:in  (cio/in #'fs/bound-syms)
   :out (cio/out #'fs/bound-syms)
   :rel (fn [[form] out] (every? (syms-in form) out))
   :num-tests 100})
