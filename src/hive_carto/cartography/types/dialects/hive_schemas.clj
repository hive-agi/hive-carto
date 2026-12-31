(ns hive-carto.cartography.types.dialects.hive-schemas
  "The hive-schemas dialect: the test FACETS that discharge ladder rungs.

   The other dialects recognize a type as WRITTEN; this one recognizes the
   suite that CHECKS it. Each facet macro is a distinct indexed form-type, so
   this dialect answers from the index alone — no source read.

   What it makes askable: not \"is there a contract here\" but \"is anything
   exercising it, and at which rung\"."
  (:require [hive-carto.cartography.types.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def head->fact
  "Facet head -> [type-kind tier].

   `deftrifecta-verified` is the DIFFERENTIAL rung, which the shared ladder
   does not name; it reports at :generative, the strongest rung below :proof
   that the vocabulary does name. Registering a :differential tier through
   `verify.vocabulary/register-tier!` and remapping it here is the extension
   point, and needs no change anywhere else."
  {"deftrifecta-from-schema" [:property-suite     :generative]
   "deftrifecta"             [:property-suite     :generative]
   "defspec"                 [:property-suite     :generative]
   "deftrifecta-verified"    [:differential-suite :generative]
   "deftrifecta-proven"      [:proof-suite        :proof]
   "deftest-typed-check"     [:type-check-suite   :typed]})

(defrecord HiveSchemasDialect []
  ports/ITypeDialect
  (dialect-id [_] :hive-schemas)
  (recognize [_ c]
    (when (map? c)
      (when-let [[kind tier] (get head->fact (:form-type c))]
        {:dialect   :hive-schemas
         :type-kind kind
         :tier      tier
         :qn        (:qn c)
         :name      (:name c)
         :ns        (:ns c)
         :lang      (:lang c)
         :file      (:file c)
         :line      (:line c)}))))

(defn dialect
  "A fresh hive-schemas dialect instance."
  []
  (->HiveSchemasDialect))
