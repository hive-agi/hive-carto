;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.tier
  "The evidence-tier vocabulary for cartography KG edges: which
   `:kg-edge/source-type` values belong to which producing engine.

   Every carto edge is stamped `:kg-edge/created-by \"cartography\"` by
   `scan.edge/->kg-edge-tx`, regardless of which engine produced it. That
   string therefore identifies the STORE SLOT's owner, not the producer.
   `:kg-edge/source-type` is the producer discriminator.

   CONTRACT
   --------
   A mark-and-sweep retraction is sound only over edges the completing pass
   re-stamps. `reconcile.edges` consequently constrains every timestamp
   sweep to a tier set, and each engine sweeps only its own:

     Clojure scan (`scan-project!` / `scan-files!`) -> `clojure-tier`
     polyglot scan (`scan-polyglot!`)               -> `(provider-tier p)`
     runtime trace (`runtime-trace/project!`)       -> `runtime-tier`

   Host-free `.cljc`: pure data + two total fns, so the polyglot promoter
   shares the provider-tier derivation without pulling in a JVM.

   Pure. No IO, no state."
  (:require [malli.core :as m]
            [clojure.string :as str]
            [hive-shape.fs.source-exts :as sx]))

(def clojure-tier
  "Source-types the Clojure scan pipeline re-stamps on every complete pass.

     :automated       LSP call edges, protocol impls, def-aliases
     :cljel-static    cljel collectors (clojure-lsp surfaces no cljel)
     :edn-structural  .edn containment
     :edn-reference   .edn config->code references
     :hiccup-render   render-tier recognition
     :schema-attached malli contracts attached to their subject
     :macroexpanded   the macroexpand-1 overlay, calls seen outside quote
     :quoted-symbol   the macroexpand-1 overlay, symbols seen ONLY inside
                      a `(quote ...)` form (e.g. `(requiring-resolve
                      'ns/f)`) — a late-bound reference, not a call
     :protocol-structural
                      defprotocol -> method :contains edges (with the
                      enclosing protocol header). Without it here the
                      sweep treated them as foreign and never retracted a
                      stale one.

   `:macroexpanded` and `:quoted-symbol` are in the set even though the
   overlay only fires when a scanned ns is loaded in this JVM: both are
   produced BY this pipeline, so whether they re-stamp is the overlay's
   business, not the sweep's."
  #{:automated
    :cljel-static
    :edn-structural
    :edn-reference
    :hiccup-render
    :schema-attached
    :macroexpanded
    :quoted-symbol
    :protocol-structural})

(def clojure-tier-exts
  "File extensions (no leading dot) the CLOJURE tier owns.

   THE SINGLE DEFINITION. The polyglot engine speaks 158 languages and
   tree-sitter ships a Clojure grammar, so it will happily index a .cljs file
   as foreign source unless something subtracts this set — and then every form
   in that file exists TWICE, the second copy under a PATH-derived namespace no
   Clojure caller can resolve.

   Lives here rather than in either tier because both must read the same set:
   the polyglot baseline calibrates its walk against it, and the promoter
   refuses a row that names one of these files.

   DERIVED, not enumerated. `tracked-source-exts-bare` is the dialect
   registry's own answer to \"which extensions does carto index?\", and a file
   carto indexes on the Clojure tier is exactly a file the polyglot tier must
   not claim. Writing the set out here made it a THIRD hand-maintained copy,
   and it had drifted: it omitted .lpy/.cljrs/.cljw, whose forms were
   therefore indexed twice."
  sx/tracked-source-exts-bare)

(defn clojure-tier-file?
  "True when `path` names a file the Clojure tier owns, so the polyglot tier
   must not claim it. False for a blank path or one with no extension —
   refusing to guess is the safe direction: an unclaimed file is indexed by the
   polyglot tier, which is what it is for.

   Host-free: `str/last-index-of`, no interop, so this stays loadable wherever
   `promote.cljc` is."
  [path]
  (boolean
   (when-let [p (some-> path str not-empty)]
     (when-let [i (str/last-index-of p ".")]
       (and (pos? i)
            (contains? clojure-tier-exts (subs p (inc i))))))))

(def runtime-tier
  "Source-types the runtime-trace projection re-stamps. Observation-derived,
   never re-derivable from source, so a static scan must not sweep it."
  #{:runtime})

(def provider-tier-suffix
  "Suffix that marks a source-type as belonging to a polyglot provider."
  "-static")

(defn provider-source-type
  "Provider keyword -> the source-type its edges carry.
   `:cbm` -> `:cbm-static`, mirroring the `:cljel-static` tier."
  [provider]
  (keyword (str (name provider) provider-tier-suffix)))

(defn provider-tier
  "Provider keyword -> the tier set `scan-polyglot!` may sweep for it.
   A singleton: one provider owns exactly the edges it stamps."
  [provider]
  #{(provider-source-type provider)})

(defn foreign-to-clojure-tier?
  "True when `source-type` was produced by an engine the Clojure scan does
   not run, so a Clojure sweep must leave it alone. Total: an unrecognised
   source-type answers true, because the conservative reading of unknown
   provenance is `not mine to retract`."
  [source-type]
  (not (contains? clojure-tier source-type)))

(def SourceType
  "One `:kg-edge/source-type`. Open by construction — the polyglot tier grows
   a member per provider, and Cardinality Decides the Construct says an open
   set gets a bare keyword, not an enum."
  :keyword)

(def TierSet
  "A non-empty set of source-types a single engine owns."
  [:set {:min 1} SourceType])

(m/=> provider-source-type [:=> [:cat :keyword] SourceType])
(m/=> provider-tier [:=> [:cat :keyword] TierSet])
(m/=> foreign-to-clojure-tier? [:=> [:cat :any] :boolean])
