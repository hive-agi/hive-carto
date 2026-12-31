;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.interceptors
  "Interceptors for transparent carto-driven file operations.

   Read-path (:file/read):
   - carto-freshness (:before) — check KG snippet freshness vs disk
   - carto-enrich    (:after)  — enrich read result with KG edge data

   Write-path (:file/write):
   - carto-resolve   (:before) — resolve :fn-name, capture pre-write state
   - carto-propagate (:after)  — diff forms, emit re-index/impact events

   Façade over three submodules (SLAP: registry | chain | errors):
   - .registry — state atoms, gates, event-chain registration
   - .chain    — public form-level navigation (read-form, resolve-form-location)
   - .errors   — error-assembly and failure classification

   The four interceptor factory fns stay here because the trifecta tests
   rely on `with-redefs` of the private bridge aliases defined in this ns —
   moving the bodies to a submodule would break the test mocks."
  (:require [clojure.string :as str]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.compression :as compression]
            [hive-carto.carto-editing.config :as cfg]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.carto-editing.enrichment :as enrich]
            [hive-carto.artisan.carto.apply.interceptors.chain :as chain]
            [hive-carto.artisan.carto.apply.interceptors.errors :as ierr]
            [hive-carto.artisan.carto.apply.interceptors.registry :as registry]
            [hive-carto.carto-editing.snippet-cache :as snippet-cache]
            [hive-carto.carto-editing.write-diff :as wdiff]
            [hive-weave.safe :as ws]
            [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-shape.fs.source-exts :as ext]
            [malli.core :as m]))

;; =============================================================================
;; Bridge Aliases (delegated to carto-editing.bridges)
;; =============================================================================

;; KG/memory/event bridge fns, content hashing, and tag helpers are in
;; hive-carto.carto-editing.bridges. Aliased here (private) because the
;; interceptor bodies below reference them by bare symbol and the trifecta
;; tests stub them via (with-redefs [hive-carto.artisan.carto.apply.interceptors/X …]).

(def ^:private sha256          #'bridges/sha256)
(def query-memory #'bridges/query-memory)

(def file-content-hash
  "Public alias of `bridges/file-content-hash` so trifecta tests can stub
   the disk-hash side-effect via `with-redefs` on the interceptors ns."
  #'bridges/file-content-hash)
(def ^:private get-entry       #'bridges/get-entry)
(def ^:private get-edges-from  #'bridges/get-edges-from)
(def ^:private get-edges-to    #'bridges/get-edges-to)
(def dispatch-event! #'bridges/dispatch-event!)
(def ^:private extract-tag     #'bridges/extract-tag)

;; Enrichment aliases — kept for test resolve + with-redefs reach
(def ^:private collect-edges-by-relation #'enrich/collect-edges-by-relation)
(def ^:private build-enrichment          #'enrich/build-enrichment)

;; Write-path aliases (delegated to carto-editing.write-diff)
(def ^:private structural-outline          #'wdiff/structural-outline)
(def ^:private read-file-content           #'wdiff/read-file-content)
(def ^:private forms-by-name               #'wdiff/forms-by-name)
(def ^:private diff-forms                  #'wdiff/diff-forms)
(def ^:private qualify-form-names          #'wdiff/qualify-form-names)
(def ^:private resolve-fn-name-to-location #'wdiff/resolve-fn-name-to-location)
(def ^:private query-caller-details        #'wdiff/query-caller-details)
(def ^:private normalize-hash              #'wdiff/normalize-hash)
(def ^:private build-propagation-events    #'wdiff/build-propagation-events)

;; Snippet-cache aliases (delegated to carto-editing.snippet-cache)
(def invalidate-snippet-cache! #'snippet-cache/invalidate-snippet-cache!)
(def ^:private find-carto-snippets-for-file #'snippet-cache/find-carto-snippets-for-file)
(def ^:private check-freshness              #'snippet-cache/check-freshness)
(def ^:private snippets->outline            #'snippet-cache/snippets->outline)

;; =============================================================================
;; 1. carto-freshness-interceptor (:before phase)
;; =============================================================================

(defn carto-freshness-interceptor
  "Create the carto-freshness interceptor for :file/read events.

   :before phase:
   - Queries KG for carto snippets matching the requested file path
   - Checks content-hash of carto snippet vs actual file on disk
   - Fresh carto: injects snippet content + outline into :carto-context, sets :carto-fresh? true
   - Stale carto: sets :carto-stale? true in coeffects, proceeds to full file read
   - No carto: passes through unchanged"
  []
  {:id     :carto-freshness
   :before (fn [ctx]
             (try
               (let [params    (get-in ctx [:coeffects :event 1])
                     file-path (or (:file params) (:path params) (when (string? params) params))]
                 (if (or (str/blank? file-path)
                         (not (ext/tracked-source-ext? file-path)))
                   ;; Not a Clojure file or no path — pass through
                   ctx
                   (let [project-id (carto-config/resolve-scope-or-pwd (:scope params))
                         snippets   (find-carto-snippets-for-file file-path project-id)
                         freshness  (check-freshness file-path snippets)
                         ;; Always stash snippets in coeffects so :after never re-queries.
                         carto-ctx  {:file     file-path
                                     :snippets (mapv #(select-keys % [:id :content :tags]) snippets)
                                     :outline  (snippets->outline snippets)}]
                     (case freshness
                       :fresh
                       (do
                         (log/debug "carto-freshness: FRESH for" file-path
                                    "—" (count snippets) "snippets")
                         (update-in ctx [:coeffects] merge
                                    {:carto-fresh?  true
                                     :carto-context carto-ctx}))

                       :stale
                       (do
                         (log/debug "carto-freshness: STALE for" file-path
                                    "— proceeding to full file read")
                         (update-in ctx [:coeffects] merge
                                    {:carto-stale?     true
                                     :carto-stale-forms (vec (keep #(extract-tag "qn:" (:tags %)) snippets))
                                     :carto-context    carto-ctx}))

                       ;; :no-carto — stash empty context so :after still short-circuits
                       :no-carto
                       (update-in ctx [:coeffects] merge
                                  {:carto-context (assoc carto-ctx :snippets [])})))))
               (catch Exception e
                 (log/debug "carto-freshness: error:" (ex-message e))
                 ctx)))})

(defn- phase-interceptor
  "Schema of an interceptor map named `id` whose only phase is `phase`."
  [id phase]
  [:map {:closed true} [:id [:= id]] [phase ifn?]])

(m/=> carto-freshness-interceptor [:=> [:cat] (phase-interceptor :carto-freshness :before)])

;; =============================================================================
;; 2. carto-enrich-interceptor (:after phase)
;; =============================================================================

(defn carto-enrich-interceptor
  "Create the carto-enrich interceptor for :file/read events.

   :after phase:
   - Batches outgoing/incoming edge lookups into 2 KG calls total (was 2N)
   - In :auto/:minimal mode (default) skips neighbor-name resolution entirely
   - In :full mode resolves names + staleness via hive-weave.parallel/bounded-pmap
   - Whole phase is wrapped in a hard time budget (enrich-budget-ms); on
     timeout the caller gets {:truncated? true} instead of a hung event loop
   - Emits :carto/re-scan event when :carto-stale? was set in :before phase"
  []
  {:id    :carto-enrich
   :after (fn [ctx]
            (try
              (let [coeffects   (:coeffects ctx)
                    params      (get-in coeffects [:event 1])
                    file-path   (or (:file params) (:path params) (when (string? params) params))
                    stale?      (:carto-stale? coeffects)
                    stale-forms (:carto-stale-forms coeffects)
                    mode        (compression/enrichment-mode params)]

                (when (and stale? (seq stale-forms) (not (str/blank? file-path)))
                  ;; Emit :carto/re-scan event for stale files (fire-and-forget)
                  (future
                    (try
                      (dispatch-event! [:carto/re-scan {:file        file-path
                                                        :stale-forms stale-forms}])
                      (catch Exception e
                        (log/debug "carto-enrich: re-scan dispatch failed:" (ex-message e))))))

                (if (and (not (str/blank? file-path))
                         (ext/tracked-source-ext? file-path))
                  ;; :before (carto-freshness) already stashed snippets in coeffects
                  ;; for every Clojure file, so :after never re-queries the vectordb.
                  (let [snippets (get-in coeffects [:carto-context :snippets])]
                    (if (seq snippets)
                      ;; Run the whole batched enrichment under a hard time budget.
                      (let [budget-ms  (cfg/enrich-budget-ms)
                            fut        (future (build-enrichment file-path snippets mode stale?))
                            enrichment (ws/deref-safe fut budget-ms
                                                      {:file       file-path
                                                       :forms      []
                                                       :mode       mode
                                                       :stale?     (boolean stale?)
                                                       :form-count (count snippets)
                                                       :truncated? true})
                            enrichment' (if (:truncated? enrichment)
                                          (ierr/wrap-enrich-truncated
                                           enrichment file-path budget-ms (count snippets) fut)
                                          (do (ierr/record-enrich-ok! file-path mode enrichment)
                                              enrichment))]
                        (assoc-in ctx [:effects :carto-enrichment] enrichment'))
                      ctx))
                  ctx))
              (catch Exception e
                (log/debug "carto-enrich: error:" (ex-message e))
                ctx)))})

(m/=> carto-enrich-interceptor [:=> [:cat] (phase-interceptor :carto-enrich :after)])

;; =============================================================================
;; 3. carto-resolve-interceptor (:before phase — write path)
;; =============================================================================

(defn- same-target
  "`resolved` when it names the file the write event addresses, or when the
   event addresses none; nil otherwise. The index can answer a qn from
   another checkout of the same project, and a :file/write whose caller
   already chose its :path must never be redirected there."
  [resolved path]
  (when resolved
    (if (and (string? path) (string? (:file resolved)))
      (let [canon (fn [^String p] (r/rescue p (.getCanonicalPath (java.io.File. p))))]
        (when (= (canon path) (canon (:file resolved)))
          resolved))
      resolved)))

(defn carto-resolve-interceptor
  "Create the carto-resolve interceptor for :file/write events (:before phase).

   When write params contain :fn-name (qualified, e.g. \"my.ns/my-fn\"),
   resolves via KG [carto qn:<fn-name>] to exact file:line:col, extracts
   the target form text, and injects :carto-resolved into coeffects.

   In all cases (fn-name or plain path), captures the file's current content
   and structural outline as :carto-old-* keys in coeffects for post-write
   diffing by the propagate interceptor.

   If no fn-name is present, passes through with just the old-content capture
   (normal file write still gets form-level diff)."
  []
  {:id     :carto-resolve
   :before (fn [ctx]
             (try
               (let [params        (get-in ctx [:coeffects :event 1])
                     fn-name       (:fn-name params)
                     file-path     (:path params)
                     project-id    (carto-config/resolve-scope-or-pwd (:scope params))
                     expected-hash (normalize-hash (:expected-hash params))
                     captured      (if fn-name
                                     ;; Carto-driven write: resolve fn-name to file:line:col
                                     (if-let [resolved (same-target (resolve-fn-name-to-location fn-name project-id) file-path)]
                                       (let [target-file (:file resolved)
                                             old-content (read-file-content target-file)
                                             old-outline (when old-content (structural-outline target-file))]
                                         {:target-file target-file
                                          :resolved    resolved
                                          :old-content old-content
                                          :old-hash    (when old-content (sha256 old-content))
                                          :old-outline old-outline})
                                       (do (log/warn "carto-resolve: could not resolve fn-name" fn-name)
                                           nil))
                                     ;; Normal path-based write — still capture old content for diffing
                                     (when (and file-path (ext/tracked-source-ext? file-path))
                                       (let [old-content (read-file-content file-path)
                                             old-outline (when old-content (structural-outline file-path))]
                                         {:target-file file-path
                                          :old-content old-content
                                          :old-hash    (when old-content (sha256 old-content))
                                          :old-outline old-outline})))]
                 (if (nil? captured)
                   ctx
                   (let [{:keys [target-file resolved old-content old-hash old-outline]} captured
                         ctx' (cond-> ctx
                                true      (assoc-in [:coeffects :carto-old-content] old-content)
                                true      (assoc-in [:coeffects :carto-old-hash] old-hash)
                                true      (assoc-in [:coeffects :carto-old-outline] old-outline)
                                true      (assoc-in [:coeffects :carto-project-id] project-id)
                                resolved  (assoc-in [:coeffects :carto-resolved] resolved))]
                     ;; Opt-in write conflict detection: caller passes :expected-hash,
                     ;; we compare vs the live disk hash captured above.
                     (if (and expected-hash old-hash
                              (not= expected-hash (normalize-hash old-hash)))
                       (let [conflict (ierr/wrap-write-conflict
                                       target-file expected-hash old-hash old-outline)]
                         (-> ctx'
                             (assoc-in [:coeffects :carto-conflict?] true)
                             (assoc-in [:coeffects :carto-conflict] conflict)))
                       ctx'))))
               (catch Exception e
                 (log/debug "carto-resolve: error:" (ex-message e))
                 ctx)))})

(m/=> carto-resolve-interceptor [:=> [:cat] (phase-interceptor :carto-resolve :before)])

;; =============================================================================
;; 4. carto-propagate-interceptor (:after phase — write path)
;; =============================================================================

(defn carto-propagate-interceptor
  "Create the carto-propagate interceptor for :file/write events (:after phase).

   After write completes, diffs old content (captured in :before by carto-resolve)
   vs new content on disk to identify which top-level forms changed.

   Injects :dispatch-n into effects with up to three events:
   - :carto/snippet-stale  — marks changed forms for re-indexing
   - :carto/edges-dirty    — flags signature changes for dependency graph update
   - :carto/impact-warning — notifies callers of changed functions with caller count

   Delete-form can additionally supply exact deleted coordinates; those travel
   only with :carto/snippet-stale so a same-named sibling remains untouched.

   No-ops gracefully when:
   - Old content was not captured (non-Clojure file)
   - Content hash is unchanged (no actual change)
   - No named forms changed (whitespace/comment-only edit)"
  []
  {:id    :carto-propagate
   :after (fn [ctx]
            (try
              (let [old-content   (get-in ctx [:coeffects :carto-old-content])
                    old-hash      (get-in ctx [:coeffects :carto-old-hash])
                    old-outline   (get-in ctx [:coeffects :carto-old-outline])
                    file-path     (or (get-in ctx [:coeffects :carto-resolved :file])
                                      (get-in ctx [:coeffects :event 1 :path]))
                    ;; a worktree file re-projects under the worktree's own
                    ;; scope id, never its parent's (CARTO-SCOPE-LEAK)
                    project-id    (carto-config/owner-scope-of-file
                                   (get-in ctx [:coeffects :carto-project-id])
                                   file-path)
                    deleted-forms (get-in ctx [:coeffects :event 1 :deleted-forms])]
                (if (and file-path old-content old-outline)
                  ;; We have pre-write state — read post-write and diff
                  (let [new-content (read-file-content file-path)
                        new-hash    (when new-content (sha256 new-content))]
                    (if (and new-content (not= old-hash new-hash))
                      ;; Content actually changed — diff top-level forms
                      (let [new-outline  (structural-outline file-path)
                            ns-name      (or (:ns new-outline) (:ns old-outline))
                            old-by-name  (forms-by-name (:forms old-outline))
                            new-by-name  (forms-by-name (when new-outline (:forms new-outline)))
                            {:keys [changed-forms sig-changes]} (diff-forms old-by-name new-by-name)
                            ;; Qualify bare names with namespace
                            qualified-forms (qualify-form-names ns-name changed-forms)
                            qualified-sigs  (into {}
                                                  (map (fn [[k v]]
                                                         [(if ns-name (str ns-name "/" k) k) v])
                                                       sig-changes))]
                        (if (seq qualified-forms)
                          (let [events (build-propagation-events
                                        file-path qualified-forms qualified-sigs project-id
                                        deleted-forms)
                                ;; Best-effort caller metadata for inline write-impact.
                                ;; Bounded so a wide fan-out doesn't block the write response.
                                callers-meta (vec
                                              (mapcat
                                               (fn [qn]
                                                 (let [entries (query-memory
                                                                ["carto" (str "qn:" qn)]
                                                                project-id :limit 1 :include-content? false :output-fields [:id])
                                                       eid (:id (first entries))]
                                                   (when eid
                                                     (query-caller-details eid 5))))
                                               qualified-forms))
                                callers-affected (count callers-meta)
                                write-summary {:file             file-path
                                               :changed-forms    (vec qualified-forms)
                                               :sig-changes      qualified-sigs
                                               :callers-affected callers-affected
                                               :callers-meta     callers-meta
                                               :warnings-queued? (boolean (seq events))}]
                            (log/info "carto-propagate:" (count qualified-forms)
                                      "forms changed in" file-path
                                      (when (seq qualified-sigs)
                                        (str " (" (count qualified-sigs) " signature changes)")))
                            ;; Invalidate the read-path snippet cache for this file
                            ;; so the next :file/read sees the new state.
                            (invalidate-snippet-cache! file-path project-id)
                            ;; Inject :dispatch-n into effects for the event system
                            ;; plus :carto-write-summary for synchronous MCP handlers.
                            (-> ctx
                                (update-in [:effects :dispatch-n]
                                           (fnil into []) events)
                                (assoc-in [:effects :carto-write-summary] write-summary)))
                          ;; No named forms changed (whitespace/comment only)
                          (do (log/debug "carto-propagate: no named form changes in" file-path)
                              ctx)))
                      ;; Content hash unchanged — no-op
                      (do (log/debug "carto-propagate: content unchanged for" file-path)
                          ctx)))
                  ;; No old content captured — pass through
                  ctx))
              (catch Exception e
                (log/debug "carto-propagate: error:" (ex-message e))
                ctx)))})

(m/=> carto-propagate-interceptor [:=> [:cat] (phase-interceptor :carto-propagate :after)])

(defn carto-tidy-on-write-interceptor
  "Create the carto-tidy-on-write interceptor for :file/write events (:after phase).

   Opt-in via services.carto.tidy-on-write? (default OFF). After a write to a
   .clj/.cljc file whose requester is NOT :carto-tidy, fires a fire-and-forget
   tidy of that file. The tidy's own write carries requester :carto-tidy, which
   the guard excludes — so a tidy write never triggers another tidy (no
   self-loop). Pure pass-through for ctx: the tidy runs on a background future.

   The gate + loop-guard decision is delegated to
   recipes.tidy/should-tidy-on-write? so it is unit-testable independent of the
   event pipeline."
  []
  {:id    :carto-tidy-on-write
   :after (fn [ctx]
            (try
              (let [params    (get-in ctx [:coeffects :event 1])
                    requester (:requester params)
                    file-path (or (get-in ctx [:coeffects :carto-resolved :file])
                                  (:path params))
                    gate      (bridges/try-resolve
                               'hive-carto.artisan.carto.recipes.tidy/should-tidy-on-write?)
                    tidy!     (bridges/try-resolve
                               'hive-carto.artisan.carto.recipes.tidy/tidy-file!)]
                (when (and gate tidy!
                           (gate {:enabled?  (carto-config/tidy-on-write?)
                                  :requester requester
                                  :file-path file-path
                                  :wrote?    (some? (get-in ctx [:coeffects :carto-old-content]))}))
                  (let [pid (get-in ctx [:coeffects :carto-project-id])]
                    (ws/safe-future
                     {:timeout-ms 30000 :name "carto/tidy-on-write"}
                     (try (tidy! {:file file-path :scope pid})
                          (catch Exception e
                            (log/debug "carto-tidy-on-write: tidy failed:"
                                       (ex-message e))))))))
              (catch Exception e
                (log/debug "carto-tidy-on-write: error:" (ex-message e))))
            ctx)})

(m/=> carto-tidy-on-write-interceptor [:=> [:cat] (phase-interceptor :carto-tidy-on-write :after)])

;; =============================================================================
;; Public API — Form-Level Navigation (re-exported from chain submodule)
;; =============================================================================

(def resolve-form-location #'chain/resolve-form-location)

(def resolve-form-location* #'chain/resolve-form-location*)
(def read-form             #'chain/read-form)

;; =============================================================================
;; Registration (re-exported from registry submodule)
;; =============================================================================

(defn register-interceptors!
  "Append all carto interceptors to their respective event chains.
   See hive-carto.artisan.carto.apply.interceptors.registry/register! for the
   full contract."
  []
  (registry/register! (carto-freshness-interceptor)
                      (carto-enrich-interceptor)
                      (carto-resolve-interceptor)
                      (carto-propagate-interceptor)
                      (carto-tidy-on-write-interceptor)))

(m/=> register-interceptors! [:=> [:cat] :nil])

(def interceptors-applied? #'registry/applied?)