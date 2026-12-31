;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.schema
  "Malli value objects for the polyglot (non-Clojure) scan surface.

   One normalized vocabulary sits between an external code-intelligence
   provider and carto's language-agnostic scan core:

     LangForm      one definition
     LangOutline   one file's definitions
     LangEdge      one relation between definitions
     PolyglotScan  one project's worth of both, plus carto entries

   `form-kinds` and `edge-relations` are CLOSED sets and are enums.
   Languages are an OPEN set: `:lang` is a bare keyword, never enumerated."
  (:require [malli.core :as m]))

(def form-kinds
  "Normalized definition kinds. Closed set.

   `:module` and `:channel` are definitions the provider tier reports that the
   Clojure tier has no analogue for: a module is the file-level namespace
   object an `imports` edge points AT, and a channel is a named transport
   endpoint. Both are promoted rather than dropped because an edge whose
   endpoint carto never indexed is a DROPPED edge — leaving modules out costs
   the whole `imports` relation, not merely the module rows."
  [:function :method :class :interface :type :variable :constant
   :module :section :route :macro :channel :other])

(def edge-relations
  "Normalized relation kinds. Closed set.

   One member per provider relationship carto INGESTS. The set is wider than
   `rel->carto-relation`'s three carto relations on purpose: the provider's
   own distinction is what a report can name and a future consumer can filter
   on, and collapsing it at the row boundary would throw that away before
   anything could read it."
  [:calls :imports :usage :defines :defines-method :contains
   :writes :inherits :raises :throws :http-calls :listens-on
   :emits :handles :tests :configures :data-flows
   ;; Each engine kind keeps its own member so a report can name it and a
   ;; consumer can filter on it.
   :implements :override :decorates :call-reference])

(def provider-statuses
  "Per-provider scan outcome. CLOSED set: the cardinality of what one
   provider's read can be is known and fixed, so this is an enum a consumer
   branches on exhaustively — never a warning string parsed after the fact.

     :ok       the provider answered and indexed at least one form
     :absent   the provider answered but the scope held no source for it — a
               legitimately empty read, kept DISTINCT from a blind one
     :refused  the provider answered but declined part of the read (a relation
               the engine capped/refused): partial coverage, not blindness
     :crashed  the provider FAILED to answer (its index/nodes/edges read
               errored, or a node read came back blind). Its language is
               UNINDEXED, so a 0 from it is `could not look`, never `nothing
               to find` — the status a crashed provider MUST carry instead of
               reading as a successful empty scan."
  [:ok :absent :refused :crashed])

(def ProviderStatus
  "One member of `provider-statuses`, as an enum schema."
  (into [:enum] provider-statuses))

(def ProviderStatusRow
  "One provider's row in a scan result: which provider, how it fared, how many
   forms it contributed, and — for a non-:ok outcome — why. `:reason` is a
   string because it carries the provider's own error value pr-str'd, so it
   survives to a reader without a schema for every provider's error shape."
  [:map
   [:provider [:maybe :keyword]]
   [:status   (into [:enum] provider-statuses)]
   [:forms    [:int {:min 0}]]
   [:reason   {:optional true} [:maybe :string]]])

(def LangForm
  "One definition, addressed the carto way (`<module>/<name>`) while keeping
   the provider's own address for relation resolution.

   `:file` is RELATIVE to the scanned root and `:abs-file` is the same file
   resolved against it. Both are kept because they answer different questions:
   `:file` is what the outline grouping and `alias-qns` join on, while
   `:abs-file` is what a reader can open. `:abs-file` is absent for a fileless
   kind and when no root was supplied.

   `:module` is the namespace half of `:qn`, minted ONCE by `row->form`: from
   the provider's own module column when it has one, from the path otherwise.
   The outline reads it off the forms rather than deriving it a second time.
   `:legacy-module`, when present, names a prior package-relative Go namespace
   that the file-scoped reap must retire after promotion.

   `:signature`, `:return-type` and `:parent` are optional because the engine
   only computes them for the callable labels — a Variable row carries none of
   them. They are kept rather than dropped because they are what makes a
   polyglot entry SEARCHABLE: without a signature the embedded content is a
   name and a file path, which no semantic query can discriminate on."
  [:map
   [:name :string]
   [:qn :string]
   [:provider-qn {:optional true} [:maybe :string]]
   [:kind (into [:enum] form-kinds)]
   [:module {:optional true} :string]
   [:legacy-module {:optional true} :string]
   [:file :string]
   [:abs-file {:optional true} [:maybe :string]]
   [:line [:maybe :int]]
   [:end-line {:optional true} [:maybe :int]]
   [:private? :boolean]
   [:test? {:optional true} :boolean]
   [:docstring {:optional true} [:maybe :string]]
   [:signature {:optional true} [:maybe :string]]
   [:return-type {:optional true} [:maybe :string]]
   [:parent {:optional true} [:maybe :string]]
   [:analysis {:optional true}
    [:map
     [:complexity {:optional true} :int]
     [:cognitive {:optional true} :int]
     [:loop-count {:optional true} :int]
     [:loop-depth {:optional true} :int]
     [:transitive-loop-depth {:optional true} :int]
     [:linear-scan-in-loop {:optional true} :int]
     [:alloc-in-loop {:optional true} :int]
     [:param-count {:optional true} :int]
     [:max-access-depth {:optional true} :int]
     [:recursive {:optional true} :boolean]
     [:recursion-in-loop {:optional true} :boolean]
     [:unguarded-recursion {:optional true} :boolean]]]])

(def LangOutline
  "One file's definitions. `:module` is the `ns:` analogue; `:lang` is
   provider-derived, never validated against a fixed list."
  [:map
   [:file :string]
   [:module :string]
   [:lang :keyword]
   [:forms [:sequential LangForm]]])

(def ReapSpec
  "What one scan asks the snippet sweep to KEEP: module -> the qns it just
   minted, and the files those qns came from. The file set scopes the sweep
   to what this scan actually outlined."
  [:map-of :string
   [:map
    [:qns [:set :string]]
    [:files [:set :string]]]])

(def ReapSummary
  "What one reap did, or why it did nothing. `:reason` is present exactly
   when no sweep ran. `:edges-retracted` is optional: entries and edges are
   separate backends and a wiring may reap only the first."
  [:map
   [:retracted [:int {:min 0}]]
   [:reason {:optional true} [:maybe :keyword]]
   [:edges-retracted {:optional true} [:int {:min 0}]]])

(def LangEdge
  "One relation, both endpoints already resolved to carto addresses.
   An optional :file is the source of the occurrence, never the target's file."
  [:map
   [:from :string]
   [:to :string]
   [:rel (into [:enum] edge-relations)]
   [:file {:optional true} :string]
   [:line {:optional true} [:maybe :int]]
   [:confidence {:optional true} [:maybe number?]]])

(def CartoEntry
  "One carto snippet entry, as the scan store expects it."
  [:map
   [:type :string]
   [:content :string]
   [:tags [:sequential :string]]
   [:duration :string]])

(def EntryInput
  "Everything one carto entry is derived from: the form plus its outline
   context. A value object so the derivation is a single-argument pure fn."
  [:map
   [:module :string]
   [:lang :keyword]
   [:form LangForm]])

(def Timings
  "Milliseconds spent per scan phase.

   OPEN by construction — `[:map-of :keyword number?]`, never an enum of the
   phases that exist today. A phase is whatever a boundary chose to measure,
   and a provider or an index step added later must be able to report its own
   cost without a schema change gating it. The known keys are :index-ms,
   :nodes-ms, :edges-ms (the provider reads), :analyze-ms (the whole pipeline,
   which CONTAINS the node and edge reads), :embed-ms, :edge-write-ms,
   :outline-hash-ms, :barren-hash-ms (the walk-and-hash pass, split so the
   filesystem walk is not hidden inside the provider's own cost), :hash-ms
   (persisting the baseline) and :total-ms.

   A key is present only when its phase RAN: deps carrying no `hash-fn` yield
   no `:hash-ms`, because a key for a phase that never ran would be a
   fabricated measurement."
  [:map-of :keyword number?])

(def PolyglotScan
  "Pipeline output: what one provider knows about one project.

   `:provider` is `[:maybe :keyword]` because the boundary DEGRADES rather than
   throws: a provider that failed to answer yields an empty scan with no
   provider and the reason in `:warnings`, and that value must still be a
   well-formed PolyglotScan the index path can consume.

   `:status` names that outcome as a FIRST-CLASS value (`provider-statuses`):
   `:ok`/`:absent`/`:refused` on the success paths, `:crashed` on the degrade
   path, so the index path reads a status rather than re-deriving one from a
   nil provider. `:reason` is the crashed provider's pr-str'd error value.

   `:timings` is optional for the same reason: a scan assembled by a caller
   that did not time its analyzer is still a valid scan."
  [:map
   [:provider [:maybe :keyword]]
   [:status {:optional true} [:maybe ProviderStatus]]
   [:reason {:optional true} [:maybe :string]]
   [:outlines [:sequential LangOutline]]
   [:entries [:map-of :string CartoEntry]]
   [:edges [:sequential LangEdge]]
   [:languages [:set :keyword]]
   [:warnings {:optional true} [:sequential :string]]
   [:timings {:optional true} [:maybe Timings]]])

(def NodeRow
  "One provider node row. String-keyed; every scalar arrives as a string."
  [:map-of :string :any])

(def EdgeRow
  "One provider edge row. String-keyed column projections plus the `:rel`
   keyword the adapter stamps on, since the engine cannot be asked for it."
  [:map-of :any :any])

(def EdgeFetch
  "What `-edges` answers: the rows it got, and the reads it could NOT get,
   each carrying why.

   A per-read failure is DATA rather than a thrown scan because the engine
   refuses a result that exceeds its row ceiling — a limit that scales with
   the repository, so on a large enough project the most ordinary relation is
   the one that fails. Reducing over the reads and aborting on the first error
   loses every OTHER relation to that one refusal; recording it keeps the rest
   and lets the report name what is missing.

   The skip unit is a READ, not a relation: one query may carry several
   relation types anchored on one source label. `:type` is therefore the
   type-set that was asked for, `:label` the anchor it was asked under, and
   `:rel` is present only when the read had narrowed to a single relation."
  [:map
   [:rows [:sequential EdgeRow]]
   [:skipped {:optional true}
    [:sequential [:map
                  [:type :string]
                  [:label {:optional true} [:maybe :string]]
                  [:rel {:optional true} [:maybe :keyword]]
                  [:reason :string]
                  ;; The engine kinds the read could not decode, on an
                  ;; unreadable-relation-type skip.
                  [:unreadable-types {:optional true} [:sequential :string]]]]]])

(def RowSpec
  "How to read ONE provider's rows: the column NAME under which each field
   arrives, the label->kind allowlist, and the kind an unlisted label falls
   through to — nil meaning the row is not a definition and is dropped.

   `:label->kind` is the single source of WHICH definitions carto ingests: the
   provider adapter derives its node queries from these keys, so a label
   absent here is never fetched rather than fetched and discarded.

   `:alias-labels` are fetched but NEVER promoted. They name rows that are not
   definitions yet appear as edge ENDPOINTS — the provider's per-file node is
   the source of every file-level relation it reports. Without them those
   relations resolve to nothing and are dropped in silence; promoting them
   instead would mint a second form for a file that already has one.

   `:module` in the node columns is OPTIONAL: a provider that knows the
   module a declaration belongs to (a compiler front end does; a syntax
   engine does not) names the column, and the promoter takes that address
   over one derived from the file path. `:legacy-module` is the former
   package-relative address when the Go adapter migrates it to a module root.

   `:exclude-exts` names extensions this provider must NOT claim, because a
   native language tier indexes them. The refusal lives in the spec so the
   promoter that reads the spec is the one that refuses."
  [:map
   [:node [:map
           [:label :string] [:name :string] [:qn :string] [:file :string]
           [:line :string] [:end-line :string] [:exported :string]
           [:test :string] [:doc :string]
           [:signature {:optional true} :string]
           [:return-type {:optional true} :string]
           [:parent {:optional true} :string]
           [:module {:optional true} :string]
           [:legacy-module {:optional true} :string]]]
   [:edge [:map
           [:from :string] [:to :string] [:line :string] [:confidence :string]]]
   [:label->kind [:map-of :string (into [:enum] form-kinds)]]
   [:alias-labels {:optional true} [:sequential :string]]
   [:exclude-exts {:optional true} [:set :string]]
   [:default-kind [:maybe (into [:enum] form-kinds)]]])

(def CartoEdge
  "One carto KG edge map as the scan store's edge writer expects it: both
   endpoints are entry IDS, not addresses, and the tier is named.
   Optional :file and :line locate the call site in the source, not the callee."
  [:map
   [:from :string]
   [:to :string]
   [:relation [:enum :depends-on :contains :implements]]
   [:source-type :keyword]
   [:confidence number?]
   [:file {:optional true} :string]
   [:line {:optional true} :int]])

(def PolyglotReport
  "What one polyglot scan did.

   `:edges-requested`/`:edges-dropped` are the honesty pair: an edge whose
   endpoint carto never indexed is dropped and counted. `:provider` is nil
   exactly when the scan degraded. `:files-barren` counts the tracked files
   the provider returned no outline for. `:reap-summary` distinguishes a
   REFUSED reap from one that found nothing, via its `:reason`.

   `:status` is the provider's FIRST-CLASS outcome (`provider-statuses`), so a
   crashed read carries `:crashed` here instead of vanishing into a warning
   string; `:reason` is its pr-str'd error value. `:provider-status` is the
   per-provider row VECTOR, present on a fold of several analyzers so no tier's
   outcome is hidden behind the aggregate.

   `:files-hashed`, `:hash-summary` and `:timings` are optional because
   `index-scan!` accepts a deps map with no `:hash-fn`."
  [:map
   [:provider         [:maybe :keyword]]
   [:status           {:optional true} [:maybe ProviderStatus]]
   [:reason           {:optional true} [:maybe :string]]
   [:provider-status  {:optional true} [:maybe [:sequential ProviderStatusRow]]]
   [:files            [:int {:min 0}]]
   [:forms            [:int {:min 0}]]
   [:entries          [:int {:min 0}]]
   [:edges-collected  [:int {:min 0}]]
   [:edges-committed  [:int {:min 0}]]
   [:edges-requested  [:int {:min 0}]]
   [:edges-dropped    [:int {:min 0}]]
   [:files-hashed     {:optional true} [:int {:min 0}]]
   [:files-barren     {:optional true} [:int {:min 0}]]
   [:hash-summary     {:optional true} [:map-of :keyword :any]]
   [:reap-summary     {:optional true} [:maybe ReapSummary]]
   [:timings          {:optional true} [:maybe Timings]]
   [:languages        [:set :keyword]]
   [:warnings         [:sequential :string]]])

(def IndexDeps
  "The injected store seams the index boundary runs on (DIP). Each is `ifn?`
   rather than a concrete store, so the index path runs without one.

   The hash seams are optional: omitting them yields an index pass that
   writes entries and edges but records no baseline. `:walk-fn` is the
   barren-file seam. `:progress-fn` is called with each phase keyword as it
   is ENTERED.

   `:reap-fn` is the delete seam. Omitted, the pass is append-only. It is
   handed a ReapSpec, what to KEEP, never a list to delete."
  [:map
   [:embed-fn        ifn?]
   [:write-edges-fn  ifn?]
   [:hash-fn         {:optional true} [:maybe ifn?]]
   [:content-hash-fn {:optional true} [:maybe ifn?]]
   [:path-fn         {:optional true} [:maybe ifn?]]
   [:walk-fn         {:optional true} [:maybe ifn?]]
   [:progress-fn     {:optional true} [:maybe ifn?]]
   [:reap-fn         {:optional true} [:maybe ifn?]]
   [:member-reap-fn  {:optional true} [:maybe ifn?]]])

(def ScanRequest
  "One polyglot scan request. `:analyzer` and `:deps` are optional injection
   points; absent, the boundary supplies the default provider and store wiring."
  [:map
   [:project-id  :string]
   [:project-dir :string]
   [:analyzer {:optional true} [:maybe :any]]
   [:deps     {:optional true} [:maybe IndexDeps]]
   [:opts     {:optional true} [:maybe :map]]])

(def schemas
  "Declarative {schema-key malli-form} bundle for the shared registry."
  {:carto.scan.polyglot/form            LangForm
   :carto.scan.polyglot/outline         LangOutline
   :carto.scan.polyglot/edge            LangEdge
   :carto.scan.polyglot/edge-fetch      EdgeFetch
   :carto.scan.polyglot/entry           CartoEntry
   :carto.scan.polyglot/input           EntryInput
   :carto.scan.polyglot/timings         Timings
   :carto.scan.polyglot/scan            PolyglotScan
   :carto.scan.polyglot/row-spec        RowSpec
   :carto.scan.polyglot/kg-edge         CartoEdge
   :carto.scan.polyglot/report          PolyglotReport
   :carto.scan.polyglot/deps            IndexDeps
   :carto.scan.polyglot/request         ScanRequest
   :carto.scan.polyglot/reap-spec       ReapSpec
   :carto.scan.polyglot/reap-summary    ReapSummary
   :carto.scan.polyglot/provider-status ProviderStatus
   :carto.scan.polyglot/provider-status-row ProviderStatusRow})

(def valid-entry? (m/validator CartoEntry))
(def valid-entry-input? (m/validator EntryInput))
(def valid-form? (m/validator LangForm))
(def valid-outline? (m/validator LangOutline))
(def valid-edge? (m/validator LangEdge))
(def valid-scan? (m/validator PolyglotScan))

(defn explain-outline
  "Malli explanation for a LangOutline, or nil when valid."
  [x]
  (m/explain LangOutline x))

(defn explain-scan
  "Malli explanation for a PolyglotScan, or nil when valid."
  [x]
  (m/explain PolyglotScan x))

(def valid-row-spec? (m/validator RowSpec))
(def valid-carto-edge? (m/validator CartoEdge))
(def valid-report? (m/validator PolyglotReport))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(m/=> explain-outline [:=> [:cat :any] [:maybe :map]])

(m/=> explain-scan [:=> [:cat :any] [:maybe :map]])
