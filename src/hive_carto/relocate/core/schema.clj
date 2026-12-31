;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.schema
  "Malli value objects for the cross-repo relocation planner — the bottom
   (types) layer of the relocate bounded context.

   Vocabulary (DDD):
     Sigma        — an INVERTIBLE prefix-rename functor: ordered
                    [from-prefix to-prefix] pairs, applied longest-from first.
     RepoRef      — a repository (id + absolute root + resolved source-roots).
     Intent       — an authorized relocation request (mode + source + target
                    + sigma).
     Relocation   — one file's move under a sigma (source/target ns + file +
                    kind). :rel/kind is derived from the source file EXTENSION,
                    never assumed .clj.
     RepoPatch    — the per-repo create-plan (data only; zero writes).
     Consumer     — a sibling repo with positive evidence from one or more of
                    the cut-edge, live kondo-ref, and dependency-coordinate probes.
     DepEdit      — a report-only dependency edit. A local coordinate can target
                    only the uncommitted override manifest.
     Violation    — one refusal rule's finding against a draft manifest, at a
                    Severity. :manifest/refuse? is derived from the vector of
                    them, never written by hand.
     PlanInput    — everything the effectful boundary collected, as pure data;
                    the single argument to the pure `build-manifest` pipeline.
     RelocationManifest — the reviewable output (waves + cycles + unclaimed +
                    ignored-referenced + repo-patches + violations).

   The schemas are the single source: they drive the m/=> contracts on the
   pure fns AND the hive-schemas.test property/mutation facets."
  (:require [malli.core :as m]
            [hive-shape.fs.source-exts :as ext]))

;; ---------------------------------------------------------------------------
;; scalar / enum leaves
;; ---------------------------------------------------------------------------

(def RelKind
  "Source-file kind, derived from the extension of :rel/from. The clojure
   dialects mirror source-exts/tracked-ext->dialect; :opaque covers
   non-dialect payloads."
  (into [:enum :opaque] ext/provenance-dialect-ids))

(def Mode
  "Relocation mode. :copy is the only authorized mode."
  [:enum :copy])

(def Bootstrap
  "Whether the target repo already exists as a hive project (:existing) or must
   be scaffolded (:create — a fresh repo with no resolvable source roots)."
  [:enum :existing :create])

(def NeString [:string {:min 1}])

(def NsName
  "A namespace name — a non-empty string."
  NeString)

;; ---------------------------------------------------------------------------
;; Sigma — the invertible prefix functor
;; ---------------------------------------------------------------------------

(def PrefixPair
  [:tuple NeString NeString])

(def Sigma
  "Ordered [from-prefix to-prefix] pairs; longest from-prefix first. Images are
   derived on demand from the pairs, never precomputed."
  [:map {:closed true}
   [:sigma/prefix-map [:vector {:gen/max 3} PrefixPair]]])

;; ---------------------------------------------------------------------------
;; repos + intent
;; ---------------------------------------------------------------------------

(def RepoRef
  [:map {:closed true}
   [:repo/id           :keyword]
   [:repo/root         NeString]
   ;; nil / absent for a fresh repo with no resolvable source roots
   [:repo/source-roots [:maybe [:vector {:gen/max 3} NeString]]]])

(def Intent
  [:map {:closed true}
   [:intent/mode   Mode]
   [:intent/source RepoRef]
   [:intent/target RepoRef]
   [:intent/sigma  Sigma]])

;; ---------------------------------------------------------------------------
;; per-file relocation + per-repo patch
;; ---------------------------------------------------------------------------

(def Relocation
  [:map {:closed true}
   [:rel/from-ns [:maybe NeString]]
   [:rel/to-ns   [:maybe NeString]]
   [:rel/from    NeString]
   [:rel/to      NeString]
   [:rel/kind    RelKind]])

(def RepoPatch
  "The create-plan for ONE repo. A nil :repo-patch/scope means downstream
   verification is skipped for this patch."
  [:map {:closed true}
   [:repo-patch/repo    :keyword]
   [:repo-patch/scope   [:maybe :keyword]]
   [:repo-patch/creates [:vector {:gen/max 3} Relocation]]])

;; ---------------------------------------------------------------------------
;; dependency plane — normalized coordinates, consumers and report-only edits
;; ---------------------------------------------------------------------------

(def LocalCoordinate
  [:map {:closed true}
   [:coord/type [:= :coord/local]]
   [:coord/value NeString]])

(def MvnCoordinate
  [:map {:closed true}
   [:coord/type [:= :coord/mvn]]
   [:coord/value NeString]])

(def GitCoordinate
  [:map {:closed true}
   [:coord/type [:= :coord/git]]
   [:coord/value [:map-of {:gen/max 3} :keyword NeString]]])

(def OpaqueCoordinate
  [:map {:closed true}
   [:coord/type [:= :coord/opaque]]
   [:coord/value NeString]])

(def Coordinate
  [:or LocalCoordinate MvnCoordinate GitCoordinate OpaqueCoordinate])

(def CommittedCoordinate
  "Coordinates safe to suggest in committed deps.edn. Local roots are excluded
   structurally, rather than rejected later by an imperative guard."
  [:or MvnCoordinate GitCoordinate])

(def DepTarget [:enum :committed :override])
(def ConsumerProbe [:enum :cut-edge :kondo-ref :dep-coord])

(def RefEvidence
  [:map {:closed true}
   [:ref/probe [:enum :cut-edge :kondo-ref]]
   [:ref/from {:optional true} NeString]
   [:ref/to NeString]
   [:ref/file {:optional true} NeString]
   [:ref/line {:optional true} [:int {:min 1}]]])

(def DeclaredDep
  [:map {:closed true}
   [:dep-decl/lib :symbol]
   [:dep-decl/coord Coordinate]
   [:dep-decl/target DepTarget]
   [:dep-decl/manifest NeString]
   [:dep-decl/alias [:maybe :keyword]]])

(def ConsumerFact
  "Boundary-collected facts for one candidate sibling repo."
  [:map {:closed true}
   [:consumer-fact/repo RepoRef]
   [:consumer-fact/refs [:vector {:gen/max 3} RefEvidence]]
   [:consumer-fact/deps [:vector {:gen/max 3} DeclaredDep]]])

(def Consumer
  [:map {:closed true}
   [:consumer/repo RepoRef]
   [:consumer/probes [:set {:min 1 :gen/max 3} ConsumerProbe]]
   [:consumer/confidence [:double {:min 0.3333333333333333 :max 1.0}]]
   [:consumer/references [:vector {:gen/max 3} RefEvidence]]
   [:consumer/dependencies [:vector {:gen/max 3} DeclaredDep]]])

(def DepEdit
  "Advisory dependency edit. The union makes
   {:coord/type :coord/local, :dep/target :committed} unrepresentable."
  [:or
   [:map {:closed true}
    [:dep/action [:enum :add :remove :replace]]
    [:dep/repo :keyword]
    [:dep/lib :symbol]
    [:dep/target [:= :committed]]
    [:dep/coord CommittedCoordinate]
    [:dep/reason :keyword]]
   [:map {:closed true}
    [:dep/action [:enum :add :remove :replace]]
    [:dep/repo :keyword]
    [:dep/lib :symbol]
    [:dep/target [:= :override]]
    [:dep/coord Coordinate]
    [:dep/reason :keyword]]])

(def DepDelta [:vector {:gen/max 3} DepEdit])

;; ---------------------------------------------------------------------------
;; wave partitioning
;; ---------------------------------------------------------------------------

(def NsAdjacency
  "Namespace dependency adjacency {from [to ...]}. `from -> to` means `from`
   depends on `to`."
  [:map-of {:gen/max 3} NeString [:vector {:gen/max 3} NeString]])

(def WeightedNsAdjacency
  "Weighted namespace dependency adjacency {from {to weight}} — the shape the
   wave layer consumes. Distinct from NsAdjacency (unweighted {from [to ...]},
   the :plan/ns-deps shape); `from -> to` means `from` depends on `to`."
  [:map-of {:gen/max 3} NsName [:map-of {:gen/max 3} NsName :int]])

(def WaveResult
  "Output of core.wave/partition-waves: each moved namespace mapped to its
   dependency tier (0 = innermost), plus the dependency cycles as sorted
   components. `:manifest/waves` is the tier-map re-grouped into an ordered
   vector-of-waves for review."
  [:map {:closed true}
   [:waves  [:map-of {:gen/max 3} NsName [:int {:min 0}]]]
   [:cycles [:vector {:gen/max 3} [:vector {:gen/max 3} NsName]]]])

;; ---------------------------------------------------------------------------
;; pure pipeline input + output
;; ---------------------------------------------------------------------------

(def NsFile
  "[ns file] pair; ns is nil for a non-namespace payload (edn / opaque)."
  [:tuple [:maybe NeString] NeString])

(def PlanInput
  "The single argument to `build-manifest`: all data the boundary collected."
  [:map {:closed true}
   [:plan/intent             Intent]
   [:plan/all-files          [:vector {:gen/max 3} NeString]]
   [:plan/ns-files           [:vector {:gen/max 3} NsFile]]
   [:plan/ns-deps            NsAdjacency]
   [:plan/ignored-referenced [:vector {:gen/max 3} NeString]]
   [:plan/target-clean?      :boolean]])

(def Severity
  "How a rule violation weighs on the relocation gate. Only :warn is advisory;
   :block refuses the plan."
  [:enum :block :warn])

(def Violation
  "One rule's finding against a draft manifest. :rule/id and :rule/severity are
   stamped by the rule that produced the finding, never by the check itself;
   :violation/subjects carries the offending file paths or namespaces and is
   empty when the finding is about the plan as a whole."
  [:map {:closed true}
   [:rule/id            :qualified-keyword]
   [:rule/severity      Severity]
   [:violation/message  NeString]
   [:violation/subjects [:vector {:gen/max 3} NeString]]])

(def RelocationManifest
  "The reviewable planner output. :manifest/violations is the ordered result of
   folding the refusal rule-chain over the draft manifest, one entry per rule
   that fired; :manifest/refuse? is DERIVED from it and is true iff some
   violation blocks. The reasons a violation can carry are the registered rules
   — a dependency cycle among moved namespaces, a claimed file outside the
   source repo root (:manifest/unrooted), a relocation whose target path lands
   off the target repo's declared source-roots (:manifest/off-target-layout),
   or a dirty target.

   Closure: every swept file appears in exactly one of :manifest/relocations,
   :manifest/unclaimed, :manifest/unrooted or :manifest/ignored-referenced.
   :manifest/off-target-layout is a diagnostic subset of :manifest/relocations'
   target paths, never a partition bucket over source files."
  [:map {:closed true}
   [:manifest/mode                Mode]
   [:manifest/bootstrap           Bootstrap]
   [:manifest/sigma               Sigma]
   [:manifest/relocations         [:vector {:gen/max 3} Relocation]]
   [:manifest/waves               [:vector {:gen/max 3} [:vector {:gen/max 3} NeString]]]
   [:manifest/cycles              [:vector {:gen/max 3} [:vector {:gen/max 3} NeString]]]
   [:manifest/unclaimed           [:vector {:gen/max 3} NeString]]
   [:manifest/unrooted            [:vector {:gen/max 3} NeString]]
   [:manifest/off-target-layout   [:vector {:gen/max 3} NeString]]
   [:manifest/ignored-referenced  [:vector {:gen/max 3} NeString]]
   [:manifest/consumers           [:vector {:gen/max 3} Consumer]]
   [:manifest/dep-delta           DepDelta]
   [:manifest/repo-patches        [:vector {:gen/max 3} RepoPatch]]
   [:manifest/target-clean?       :boolean]
   [:manifest/violations          [:vector {:gen/max 3} Violation]]
   [:manifest/refuse?             :boolean]])

(def schemas
  "Declarative {schema-key malli-form} bundle for the relocate value objects."
  {:relocate/rel-kind      RelKind
   :relocate/mode          Mode
   :relocate/bootstrap     Bootstrap
   :relocate/sigma         Sigma
   :relocate/repo-ref      RepoRef
   :relocate/intent        Intent
   :relocate/relocation    Relocation
   :relocate/repo-patch    RepoPatch
   :relocate/local-coordinate LocalCoordinate
   :relocate/mvn-coordinate MvnCoordinate
   :relocate/git-coordinate GitCoordinate
   :relocate/opaque-coordinate OpaqueCoordinate
   :relocate/coordinate Coordinate
   :relocate/committed-coordinate CommittedCoordinate
   :relocate/dep-target DepTarget
   :relocate/consumer-probe ConsumerProbe
   :relocate/ref-evidence RefEvidence
   :relocate/declared-dep DeclaredDep
   :relocate/consumer-fact ConsumerFact
   :relocate/consumer Consumer
   :relocate/dep-edit DepEdit
   :relocate/dep-delta DepDelta
   :relocate/ns-adjacency  NsAdjacency
   :relocate/weighted-ns-adjacency WeightedNsAdjacency
   :relocate/wave-result   WaveResult
   :relocate/plan-input    PlanInput
   :relocate/severity      Severity
   :relocate/violation     Violation
   :relocate/manifest      RelocationManifest})

(defn valid?
  "True when `v` conforms to the schema registered under `k`."
  [k v]
  (m/validate (get schemas k) v))
