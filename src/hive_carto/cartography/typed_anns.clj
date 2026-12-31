(ns ^:typed.clojure hive-carto.cartography.typed-anns
  "Annotations-as-data for the :typed rung: t/ann for library vars and
   production certificate-algebra vars. Checked by TypedClojureVerifier
   before its target when supplied via {:ann-nses [...]} config."
  {:clj-kondo/config '{:linters {:unresolved-symbol {:level :off}
                                 :unresolved-var    {:level :off}}}}
  (:require [typed.clojure :as t]
            [hive-carto.cartography.verify.certificate]
            [hive-carto.cartography.verify.schema]
            [hive-carto.cartography.verify.vocabulary]
            [hive-carto.cartography.verify.proofs]
            [hive-contracts.lattice]
            [hive-spi.schema.registry]
            [hive-carto.cartography.types.schema]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(t/defalias Tier (t/U ':none ':structural ':malli ':typed ':generative ':proof))
(t/defalias Verdict (t/U ':proven ':unknown ':needs-review ':refuted))
(t/defalias Cert
  (t/HMap :mandatory {:tier Tier
                      :verdict Verdict
                      :obligations (t/Set t/Any)
                      :anchors (t/Set t/Any)
                      :evidence (t/Map t/Any t/Any)}))

(t/ann hive-carto.cartography.verify.certificate/tier-rank (t/Map Tier t/Int))
(t/ann hive-carto.cartography.verify.certificate/meet-tier [Tier Tier :-> Tier])
(t/ann hive-carto.cartography.verify.certificate/combine-verdict [Verdict Verdict :-> Verdict])
(t/ann hive-carto.cartography.verify.certificate/compose [Cert Cert :-> Cert])
(t/ann hive-carto.cartography.verify.certificate/certify-all [(t/Seqable Cert) :-> Cert])
(t/ann hive-carto.cartography.verify.certificate/discharged? [Cert Tier :-> t/Bool])
(t/ann hive-carto.cartography.verify.certificate/identity-certificate Cert)

;; ---------------------------------------------------------------------------
;; Library seam: what `m/=>` expands to. Every contracted namespace hits this,
;; so one annotation here unblocks the rung for all of them.
;; ---------------------------------------------------------------------------

(t/ann ^:no-check malli.core/-register-function-schema!
       (t/IFn [t/Any t/Any t/Any t/Any :-> t/Any]
              [t/Any t/Any t/Any t/Any t/Any t/Any :-> t/Any]))

;; The malli registry read side. `function-schemas` is ns-sym -> sym -> entry;
;; typing the leaf as Any is what keeps `(:schema entry)` from poisoning the
;; callers that walk it.
(t/ann ^:no-check malli.core/function-schemas
       (t/IFn [:-> (t/Map t/Any (t/Map t/Any t/Any))]
              [t/Any :-> (t/Map t/Any (t/Map t/Any t/Any))]))
(t/ann ^:no-check malli.core/form (t/IFn [t/Any :-> t/Any] [t/Any t/Any :-> t/Any]))

;; Malli schema vars are plain data (vectors), not functions.
(t/ann ^:no-check hive-carto.cartography.verify.schema/Certificate t/Any)
(t/ann ^:no-check hive-carto.cartography.verify.schema/Tier t/Any)
(t/ann ^:no-check hive-carto.cartography.verify.schema/Verdict t/Any)
(t/ann ^:no-check hive-carto.cartography.verify.schema/VerifierKey t/Any)
(t/ann ^:no-check hive-carto.cartography.verify.schema/VerifyStatus t/Any)
(t/ann ^:no-check hive-carto.cartography.verify.schema/VerifyReport t/Any)
(t/ann ^:no-check hive-carto.cartography.verify.schema/LadderReport t/Any)
(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/VerifierKey t/Any)
(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/Tier t/Any)


;; ---------------------------------------------------------------------------
;; types.schema — the cross-language type/schema value objects. Malli schema
;; vars are plain data (vectors and keywords), not functions.
;; ---------------------------------------------------------------------------

(t/ann ^:no-check hive-carto.cartography.types.schema/Tier t/Any)
(t/ann ^:no-check hive-carto.cartography.types.schema/TypeKind t/Any)
(t/ann ^:no-check hive-carto.cartography.types.schema/TypeCandidate t/Any)
(t/ann ^:no-check hive-carto.cartography.types.schema/TypeFact t/Any)
(t/ann ^:no-check hive-carto.cartography.types.schema/LadderProfile t/Any)
(t/ann ^:no-check hive-spi.schema.registry/register-all! (t/IFn [t/Any :-> t/Any] [t/Any t/Any :-> t/Any]))

;; ---------------------------------------------------------------------------
;; verify.proofs — the ansatz artifact index.
;; ---------------------------------------------------------------------------

(t/defalias ArtifactRef
  (t/HMap :mandatory {:law-id t/Kw :theorem t/Sym :artifact t/Str :prover t/Kw}))

(t/ann ^:no-check hive-carto.cartography.verify.proofs/artifacts*
       (t/Atom1 (t/Map t/Kw ArtifactRef)))
(t/ann ^:no-check hive-carto.cartography.verify.proofs/ArtifactRef t/Any)

;; A tier's registry row. :key is t/Any, not Tier: an ORTHOGONAL facet
;; (:model-check) registers a key that is deliberately outside the Tier union.
(t/defalias TierSpec
  (t/HMap :mandatory {:key t/Any :rank t/Num :label t/Any
                      :ladder? t/Any :verifier? t/Any}))

(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/core-tiers (t/Map t/Any TierSpec))
(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/tiers* (t/Atom1 (t/Map t/Any TierSpec)))
(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/by-rank [(t/Seqable TierSpec) :-> (t/Vec t/Any)])

(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/top-tier [:-> Tier])
(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/schema-tier-rank [:-> (t/Map Tier t/Int)])
;; schema-tier-keys is Tier-valued because a certificate may only carry these;
;; verifier-keys is t/Any-valued because an ORTHOGONAL addon rung contributes a
;; verifier key that is deliberately outside the Tier union.
(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/schema-tier-keys [:-> (t/Vec Tier)])
(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/verifier-keys [:-> (t/Vec t/Any)])
(t/ann ^:no-check hive-carto.cartography.verify.vocabulary/verifier-key? [t/Any :-> t/Bool])

(t/ann ^:no-check hive-contracts.lattice/ranked-chain
       (t/IFn [t/Any t/Any :-> t/Any] [t/Any t/Any t/Any :-> t/Any]))
;; A lattice meet returns an element of the SAME carrier as its operands —
;; that is what makes meet-tier :-> Tier provable rather than Any.
(t/ann ^:no-check hive-contracts.lattice/meet (t/All [x] [t/Any x x :-> x]))

(t/ann ^:no-check hive-carto.cartography.verify.certificate/verdict-severity (t/Map Verdict t/Int))
(t/ann ^:no-check hive-carto.cartography.verify.certificate/top-tier Tier)
(t/ann ^:no-check hive-carto.cartography.verify.certificate/tier-lattice t/Any)
