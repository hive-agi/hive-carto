(ns ^:typed.clojure hive-carto.cartography.verify.foreign
  "A FOREIGN function's proof obligation: the entry that names it, admission
   of the ansatz artifact that discharges it, and the certificate it earns.

   The artifact is minted outside carto (hive-ansatz proves the forms a
   language tier lifts and persists them content-addressed); carto admits
   the reference into its proof index and reads the certificate off it."
  (:require [malli.core :as m]
            [hive-carto.artisan.carto.algebra.laws :as laws]
            [hive-carto.cartography.verify.producer :as producer]
            [hive-carto.cartography.verify.proofs :as proofs]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn obligation-entry
  "The obligation registry entry for `law-id`: a foreign-lift law preserves
   behaviour and stands at :none until an artifact discharges it."
  [law-id]
  {:law/id                 law-id
   :law/family             :foreign-lift
   :law/preserves-behavior? true
   :law/tier               :none})

(m/=> obligation-entry [:=> [:cat :qualified-keyword] [:map [:law/id :qualified-keyword]]])

(defn admit!
  "Register `artifact-ref` (an ansatz proof of a foreign obligation) so the
   law it names certifies at :proof. Idempotent. Returns the law id."
  [artifact-ref]
  (laws/register-obligation! (obligation-entry (:law-id artifact-ref)))
  (proofs/register! artifact-ref))

(m/=> admit! [:=> [:cat proofs/ArtifactRef] :qualified-keyword])

(defn certificate
  "The evidence-only certificate the foreign declaration `qn` in `lang`
   earns from its obligation under the live proof index."
  [lang qn]
  (let [id (proofs/foreign-law-id lang qn)]
    (producer/certify-evidence {:statuses    {}
                                :anchors     [qn]
                                :obligations [id]
                                :proofs      (proofs/index)})))

(m/=> certificate [:=> [:cat :string :string] [:map [:tier :keyword] [:verdict :keyword]]])
