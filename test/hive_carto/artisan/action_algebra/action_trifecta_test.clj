;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.action-trifecta-test
  "Schema-derived facets for `action`, driven by its own `m/=>` contracts."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: an Action's laws are exactly the laws its verb declares.
(hst/deftrifecta-from-schema laws-for-reads-the-verb-table
  action/laws-for
  {:in  (cio/in #'action/laws-for)
   :out (cio/out #'action/laws-for)
   :rel (fn [[a] out]
          (if (= :action/seq (:adt/variant a))
            (= out (vec (distinct (mapcat action/laws-for (action/members a)))))
            (= out (vec (get action/action-laws (:adt/variant a) [])))))
   :num-tests 100})

;; THEOREM: the touched files are exactly the :file addresses among the
;; touched addresses.
(hst/deftrifecta-from-schema touched-files-are-the-file-addresses
  action/touched-files
  {:in  (cio/in #'action/touched-files)
   :out (cio/out #'action/touched-files)
   :rel (fn [[a] out]
          (= out (into #{} (comp (filter #(= :file (:addr/kind %))) (map :value))
                       (action/touched-addresses a))))
   :num-tests 100})

;; THEOREM: a qn address round-trips its value under kind :qn.
(hst/deftrifecta-from-schema qn-address-tags-the-kind
  action/qn-address
  {:in  (cio/in #'action/qn-address)
   :out action/Address
   :rel (fn [[s] out] (= out {:addr/kind :qn :value s}))
   :num-tests 100})
