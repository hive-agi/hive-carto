(ns ^:typed.clojure hive-carto.cartography.verify.schema
  "Malli value objects for the ICompileVerifier port (CARTO-VERIFY ladder
   execution)."
  (:require [hive-spi.schema.registry :as reg]
            [hive-carto.cartography.verify.vocabulary :as vocab]))

(def VerifierKey
  "A verifier's key. Registry-backed (see verify.vocabulary): an IAddon-registered
   rung validates without editing any core enum here."
  vocab/VerifierKey)

(def VerifierInfo
  "A verifier's self-description."
  [:map {:closed true}
   [:rung [:int {:min 0 :max 9}]]
   [:key VerifierKey]
   [:label :string]
   [:available :boolean]
   [:requires [:set :symbol]]])

(def VerifyTarget
  "What a verifier runs against. Boundary-permissive: each rung picks the
   keys it needs and skips when they are absent. :gen/max bounds generation
   only (validation accepts any length): nested inside LadderReport an unbounded
   :paths vector grows with test.check's size and exhausts the heap."
  [:map
   [:ns {:optional true} :symbol]
   [:file {:optional true} :string]
   [:paths {:optional true} [:vector {:gen/max 4} :string]]
   [:opts {:optional true} :map]])

(def VerifyStatus
  "Rung outcome: :ok discharged, :fail evidence ran and failed, :skip the
   rung could not run (missing dependency, missing target key, no prover)."
  [:enum :ok :fail :skip])

(def ReportTarget
  "What a report echoes back as its :target: the VerifyTarget map the ladder ran
   against, or the bare namespace symbol a single rung (:typed) was handed.
   Validation stays permissive (:any); the :gen/schema bounds generation, because
   malli's :any generator is recursive and unbounded and OOMs test.check when a
   property generates over VerifyReport."
  [:any {:gen/schema [:or :symbol VerifyTarget]}])

(def VerifyReport
  [:map {:closed true}
   [:rung :int]
   [:key VerifierKey]
   [:status VerifyStatus]
   [:target ReportTarget]
   [:details :map]])

(def LadderReport
  "One ladder run: the target, every rung's report, the highest :ok rung and
   whether all rungs passed. :gen/max on :reports bounds generation only (a ladder
   has a handful of rungs); unbounded it grows with test.check's size, and a
   [:sequential LadderReport] property then OOMs the JVM."
  [:map {:closed true}
   [:target ReportTarget]
   [:reports [:vector {:gen/max 8} VerifyReport]]
   [:highest-ok [:maybe :int]]
   [:all-ok :boolean]])

(def Tier
  "Strongest verifier rung a certificate has discharged.
   Totally ordered: :none < :structural < :malli < :typed < :generative < :proof.
   Shares the VerifierKey vocabulary, plus :none for \"nothing discharged\".
   Registry-backed (see verify.vocabulary) so a new ladder tier extends it here."
  vocab/Tier)

(def Verdict
  "Standing of a certificate's claim. :proven discharged; :unknown not run;
   :needs-review human gate required; :refuted evidence ran and contradicted."
  [:enum :proven :unknown :needs-review :refuted])

(def Certificate
  "Witness carried alongside a patch: what was proven, how strongly, over which
   anchors, discharging which algebra-law obligations.

   :anchors are anchor IDENTITIES (qualified-name strings) — identity is all the
   composition compatibility check needs. :evidence is opaque provenance
   (rung reports, iso results, proof refs), combined by merge."
  [:map {:closed true}
   [:tier Tier]
   [:verdict Verdict]
   [:obligations [:set :keyword]]
   [:anchors [:set :string]]
   [:evidence [:map-of {:gen/schema [:map-of :keyword :string]} :keyword :any]]])

(def registered-keys
  (reg/register-all!
   {:carto.verify/tier          Tier
    :carto.verify/verdict       Verdict
    :carto.verify/certificate   Certificate
    :carto.verify/verify-report VerifyReport
    :carto.verify/ladder-report LadderReport}))