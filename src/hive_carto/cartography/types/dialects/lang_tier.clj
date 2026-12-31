(ns hive-carto.cartography.types.dialects.lang-tier
  "The lang-tier dialect: a FOREIGN declaration whose tier stated its own
   signature as a malli contract.

   The candidate arrives from the foreign source leg already carrying the
   tier's Contract under `:contract` and the provability judgement under
   `:provable`, because asking a tier is a read the leg pays once; this
   dialect does no I/O and resolves nothing, which is what the ITypeDialect
   contract demands. It recognizes exactly the candidates that carry a
   Contract and abstains on everything else.

   The fact it answers is :malli-rung evidence: a signature WRITTEN in the
   language's own type notation, projected to the malli schema every other
   rung derives from. `:provable?` rides on the fact so a caller can count
   how many of a scope's foreign functions the kernel could carry, and
   `:unmapped` names the type spellings the tier could not map, so a hole in
   a contract is visible rather than hidden inside :any."
  (:require [hive-carto.cartography.types.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn contract?
  "True when `c` carries a hive-shape Contract: a map whose `:schema` is a
   `[:=> ...]` vector and whose `:unmapped` is a vector. Pure and total."
  [c]
  (boolean
   (and (map? c)
        (vector? (:schema c))
        (= :=> (first (:schema c)))
        (vector? (:unmapped c)))))

(defrecord LangTierDialect []
  ports/ITypeDialect
  (dialect-id [_] :lang-tier)
  (recognize [_ c]
    (when (and (map? c) (contract? (:contract c)))
      (let [contract (:contract c)
            provable (:provable c)]
        (cond-> {:dialect   :lang-tier
                 :type-kind :contract
                 :tier      (if (map? (:proof c)) :proof :malli)
                 :qn        (:qn c)
                 :name      (:name c)
                 :ns        (:ns c)
                 :subject   (:qn c)
                 :lang      (:lang c)
                 :file      (:file c)
                 :line      (:line c)
                 :unmapped  (:unmapped contract)}
          (map? provable) (assoc :provable? (boolean (:provable? provable))
                                 :reasons (vec (:reasons provable))))))))

(defn dialect
  "A fresh lang-tier dialect instance."
  []
  (->LangTierDialect))
