;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.path-witness
  "Composition of a chain's per-edge certificates into ONE path-level tier.

   A chain is only as strong as its weakest edge, so the composition is the
   FLOOR over the edges' discharged tiers, ranked by `certificate/tier-rank`.

   No unit may stand in for a missing edge. An EMPTY chain composes to
   `unknown-tier`, and so does any edge whose certificate is absent, carries a
   tier outside the vocabulary, or has not been proven. `unknown-tier` is the
   explicit bottom: it is not a member of `certificate/tier-rank`, it sits below
   every tier, and it meets none of them."
  (:require [hive-carto.cartography.verify.certificate :as certificate]
            [hive-carto.cartography.verify.schema :as verify-schema]
            [malli.core :as m]
            [hive-contracts.lattice :as lat]))

(def unknown-tier
  "Explicit bottom of the composition lattice: no tier can be read off this
   chain. Deliberately absent from `certificate/tier-rank`, so it can never be
   ranked against a real tier."
  :unknown)

(def ComposedTier
  "A composed tier claim: one certificate tier, or the explicit bottom."
  [:or [:= unknown-tier] verify-schema/Tier])

(defn edge-tier
  "The tier `edge`'s certificate has DISCHARGED.

   `unknown-tier` whenever the edge carries no certificate, carries a tier
   outside `certificate/tier-rank`, or carries a verdict other than `:proven` —
   an unearned tier never reads as a discharged one."
  [edge]
  (let [certificate (:edge/certificate edge)
        tier (:tier certificate)]
    (if (and (= :proven (:verdict certificate))
             (contains? certificate/tier-rank tier))
      tier
      unknown-tier)))

(defn edge-tiers
  "Discharged tier of every edge, in chain order. Always as long as `edges`: an
   edge that discharges nothing is reported as `unknown-tier`, never dropped."
  [edges]
  (mapv edge-tier edges))

(def composition-lattice
  "The certificate chain with `unknown-tier` as its absorbing bottom, so a
   single unproven edge drags the whole composition down without the fold
   having to test for it."
  (lat/ranked-chain certificate/tier-rank certificate/top-tier unknown-tier))

(defn compose-tier
  "FLOOR of the chain's discharged tiers.

   An EMPTY chain composes to `unknown-tier` — never the top tier, never nil.
   That case stays explicit: the lattice's identity IS the top tier, which is
   the opposite of what an absent chain should claim.

   A single `unknown-tier` edge drags the whole composition to the bottom,
   which the lattice's absorbing element handles."
  [edges]
  (let [tiers (edge-tiers edges)]
    (if (empty? tiers)
      unknown-tier
      (lat/meet-all composition-lattice tiers))))

(defn meets-tier?
  "True iff `composed` is a real tier ranked at or above `required`.

   False when either side is `unknown-tier` or absent from
   `certificate/tier-rank`: an unreadable comparison REFUSES, never passes."
  [composed required]
  (let [composed-rank (get certificate/tier-rank composed)
        required-rank (get certificate/tier-rank required)]
    (boolean (and (not= unknown-tier composed)
                  (not= unknown-tier required)
                  composed-rank
                  required-rank
                  (>= (long composed-rank) (long required-rank))))))

(defn composition-shortfall
  "Nil iff `edges` compose to a tier meeting `required-tier`; otherwise the
   typed evidence of the shortfall — composed floor, per-edge tiers, and the
   tier that was demanded.

   Nil is the PASS branch, so an unreadable composition never reaches it:
   `unknown-tier` is always a shortfall."
  [edges required-tier]
  (let [composed (compose-tier edges)]
    (when-not (meets-tier? composed required-tier)
      {:path/composed-tier composed
       :path/edge-tiers (edge-tiers edges)
       :path/required-tier required-tier})))

(m/=> edge-tier [:=> [:cat :any] ComposedTier])
(m/=> edge-tiers
      [:=> [:cat [:maybe [:sequential :any]]] [:vector ComposedTier]])
(m/=> compose-tier [:=> [:cat [:maybe [:sequential :any]]] ComposedTier])
(m/=> meets-tier? [:=> [:cat :any :any] :boolean])
(m/=> composition-shortfall
      [:=> [:cat [:maybe [:sequential :any]] :any] [:maybe :map]])
