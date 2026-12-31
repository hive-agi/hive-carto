;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.effect-oracle
  "U4.1 Hot-Reload Effect Oracle — edit-time poisoning prediction.

   Phase 4 / EPIC 20260502003335-3ac8ab9b / Milestone 20260502003410-2fdca12d.

   Goal
   ----
   Before applying an edit to a `defprotocol`, predict which `defrecord`s
   will need redef and whether `:reload-all` will poison the JVM. Surface
   the cascade BEFORE the edit, not after the JVM goes red.

   Use case (from an earlier bug report):
     \"If you edit hive-mcp.knowledge-graph.protocol/IKGStore, 5 defrecords
      in [a/b/c/d/e] will need redef. Reload-all WILL poison
      iapetos.collector/Collector + milvus-clj.client/IMilvusCore +
      hive-weave.pool/IBindingConveyor → JVM restart required.
      Reload-individual is safe.\"

   Reactive precedent: an earlier design decision documents the
   post-mortem that motivated this oracle. The KG already carries protocol↔impl
   `:implements` edges (record→protocol). The oracle reverses the traversal
   (incoming-to a protocol) to enumerate impacts, then overlays the static
   poison-cascade list to flag `:reload-all` hazards.

   Output shape
   ------------
   `(predict-edit-effect intent project-id)` returns:

     {:edit-effect-oracle
      {:proposed-edit {:qn \"ns/IFoo\" :op :modify-protocol-method}
       :predicts {:form-type               :defprotocol|:defn|:defrecord|...
                  :defrecord-impacts       #{\"ns.A\" \"ns.B\" ...}
                  :impl-count              N
                  :reload-safe?            bool   ;; :reload-all safe?
                  :reload-individual-safe? bool   ;; (require ... :reload) safe?
                  :poison-cascade          [...]  ;; static known-poisoning protos
                  :recovery                str    ;; \"JVM restart\" | \"none\"
                  :recommendation          str}}}

   Tolerance
   ---------
   - Missing carto data → empty impacts, neutral prediction.
   - Non-protocol qn → :reload-safe? true, empty poison-cascade.
   - Edge-store unavailable (hive-mcp not on classpath) → graceful empty.
   - All side-effects guarded with try/catch.

   Hooking
   -------
   The standalone API (`predict-edit-effect`, `oracle-warning`) is the
   primary surface. A future write-path interceptor can call it from
   `:before` :file/write to inject `:carto-oracle-warning` into coeffects;
   that wiring is intentionally out-of-scope here so the lib is
   independently usable from MCP tool handlers + tests."
  (:require [hive-carto.resolve :as lazy]
            [clojure.set :as set]
            [clojure.string :as str]
            [hive-carto.carto-editing.protocols :as cp]
            [hive-carto.carto-editing.queries :as cq]
            [rewrite-clj.zip :as z]
            [hive-spi.log.ports :as log]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Static configuration — known-poisoning protocols
;; =============================================================================

(def default-poisoning-protocols
  "Protocols known to poison the JVM on `(require ... :reload-all)`.

   Sourced from an earlier design decision (2026-04-29 incident).
   When any defprotocol in the dep tree is reloaded, existing record
   instances orphan their dispatch — these three are the canary protocols
   that always cascade when reload-all walks the dep tree from a heavily-
   wired ns.

   Override via the `:poisoning-protocols` opts key on
   `predict-edit-effect`."
  ["iapetos.collector/Collector"
   "milvus-clj.client/IMilvusCore"
   "hive-weave.pool/IBindingConveyor"])

(def reload-all-recovery
  "Recovery string surfaced when `:reload-all` would poison the JVM."
  "JVM restart")

(def in-place-recovery
  "Recovery string surfaced when carto write-form / `(require :reload)` is
   safe to use (no JVM restart needed)."
  "none — carto write-form updates the var in-place")

;; =============================================================================
;; Tag introspection — pure helpers over snippet entries
;; =============================================================================

(defn- extract-tag-prefix
  "Pull the value following `prefix:` from a tag-set, or nil. Pure."
  [prefix tags]
  (some (fn [t]
          (when (and (string? t) (str/starts-with? t prefix))
            (subs t (count prefix))))
        tags))

(defn form-type-of
  "Return the `form:` tag value for a snippet entry as a string, or nil.
   Examples: \"defprotocol\", \"defrecord\", \"defn\". Pure."
  [snippet]
  (extract-tag-prefix "form:" (:tags snippet)))

(defn entry->qn
  "Pull the `qn:` tag from a snippet entry. Pure."
  [entry]
  (extract-tag-prefix "qn:" (:tags entry)))

(defn protocol-snippet?
  "True iff the snippet was indexed as a `defprotocol`. Pure."
  [snippet]
  (= "defprotocol" (form-type-of snippet)))

;; =============================================================================
;; KG bridges — lazy, error-tolerant requiring-resolve
;;
;; Mirrors the pattern in carto-editing.queries (try-resolve guards the
;; addon boundary so this ns can load without hive-mcp on the classpath).
;; =============================================================================

(def ^:private try-resolve #'lazy/try-resolve)

(defn- batch-get-edges-to
  "Batch incoming-edge lookup — :carto slot first, legacy default store
   fallback (read.edge-helpers). Returns `{node-id [edge-conf...]}` or `{}`
   on miss / failure."
  ([node-ids] (batch-get-edges-to node-ids nil))
  ([node-ids scope]
   (let [ids (seq node-ids)]
     (when ids
       (if-let [f (try-resolve 'hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-to)]
         (rescue {}
           (or (f (vec ids) scope) {}))
         (when-let [f1 (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-to)]
           (into {}
                 (map (fn [id]
                        [id (rescue []
                              (or (f1 id scope) []))]))
                 ids)))))))

(defn- get-entry-by-id
  "Lazy bridge to the carto-facade entry lookup. Returns nil on miss."
  [id]
  (when id
    (when-let [f (try-resolve 'hive-carto.cartography.vectordb-facade/get-entry-by-id)]
      (rescue nil
        (f id)))))

;; =============================================================================
;; Reverse :implements traversal — protocol → defrecord impacts
;; =============================================================================

(defn- implements-edge?
  "Predicate: edge has relation = :implements. Pure."
  [edge]
  (= :implements (:kg-edge/relation edge)))

(defn find-impls-of-protocol
  "Return the set of impl qns (defrecord/deftype/extend-type/extend-protocol)
   whose `:implements` edges land at the protocol identified by `protocol-qn`.

   Tolerates missing carto data: returns `#{}` when the qn cannot be
   resolved or the KG facade is unreachable.

   Override the resolver via `:resolver` opt for tests."
  ([protocol-qn project-id]
   (find-impls-of-protocol protocol-qn project-id {}))
  ([protocol-qn project-id {:keys [resolver edges-fn entry-fn]
                            :or   {resolver cq/default-resolver
                                   edges-fn batch-get-edges-to
                                   entry-fn get-entry-by-id}}]
   (try
     (if-let [resolved (cp/resolve-qn resolver protocol-qn project-id)]
       (let [entry-ids (cq/entry-ids-of resolved)
             by-id     (or (edges-fn entry-ids project-id) {})
             incoming  (cq/union-edges by-id entry-ids)
             impl-ids  (->> incoming
                            (filter implements-edge?)
                            (keep :kg-edge/from)
                            distinct)]
         (->> impl-ids
              (keep #(entry->qn (entry-fn %)))
              (into #{})))
       #{})
     (catch Exception e
       (log/debug "effect-oracle: find-impls-of-protocol failed:" (ex-message e))
       #{}))))

;; =============================================================================
;; Method-name extraction — rewrite-clj over defprotocol body
;; =============================================================================

(defn- safe-sexpr [zloc]
  (rescue nil
    (z/sexpr zloc)))

(defn- list-method-name
  "Return the leading method-name string for a `(name [args] doc?)` list,
   or nil. Mirrors `protocol-impl-gap/method-name-of-list` so behavior is
   consistent across detectors."
  [list-zloc]
  (when (and list-zloc (= :list (z/tag list-zloc)))
    (when-let [head (z/down list-zloc)]
      (let [head-sym (when (= :token (z/tag head)) (safe-sexpr head))
            args     (z/right head)]
        (when (and (symbol? head-sym)
                   args
                   (= :vector (z/tag args)))
          (name head-sym))))))

(defn protocol-method-names
  "Set of method-name strings declared inside a `(defprotocol …)` form.

   Walks the top-level children of the form. Skips the protocol name and
   docstring; collects every `(method-name [args] …)` shape. Tolerates
   unparseable / non-defprotocol input by returning `#{}`."
  [content]
  (if-not (and (string? content) (seq content))
    #{}
    (rescue #{}
      (let [zloc (z/of-string content)]
              (if-not zloc
                #{}
                (loop [child (z/down zloc) acc #{}]
                  (if (nil? child)
                    acc
                    (recur (z/right child)
                           (if-let [m (list-method-name child)]
                             (conj acc m)
                             acc)))))))))

;; =============================================================================
;; Op classification — diff method-name sets
;; =============================================================================

(defn classify-op
  "Compare `current-content` and `proposed-content` for a defprotocol form.
   Returns one of:

     :no-change                 — strings byte-equal
     :add-protocol-method       — new method-name(s) appear
     :remove-protocol-method    — old method-name(s) absent
     :rename-protocol-method    — symmetric difference (add + remove)
     :modify-protocol-method    — same name set, different body
     :replace-defprotocol       — both unparseable / fallback

   Pure — `protocol-method-names` is total over strings."
  [current-content proposed-content]
  (cond
    (= current-content proposed-content)
    :no-change

    :else
    (let [old (protocol-method-names current-content)
          new (protocol-method-names proposed-content)]
      (cond
        (and (empty? old) (empty? new))
        :replace-defprotocol

        (and (seq (set/difference new old))
             (seq (set/difference old new)))
        :rename-protocol-method

        (seq (set/difference new old))
        :add-protocol-method

        (seq (set/difference old new))
        :remove-protocol-method

        :else
        :modify-protocol-method))))

;; =============================================================================
;; Recommendation builder
;; =============================================================================

(defn- build-recommendation
  [{:keys [protocol? impl-count]}]
  (cond
    (not protocol?)
    "Standard edit. No protocol↔impl cascade. Reload-all is safe."

    (zero? impl-count)
    (str "Defprotocol with no live impls in the carto store. "
         "Carto write-form updates the var in-place safely. "
         "Avoid `(require ... :reload-all)` — it walks the dep tree and "
         "will still poison the known cascade protocols.")

    :else
    (str impl-count " defrecord(s) will need redef after this edit. "
         "DO NOT use `(require ... :reload-all)` — protocol-var rebinding "
         "orphans existing record instances. Carto write-form is safe "
         "(in-place var update); for runtime smoke use `(require '<ns> :reload)` "
         "scoped to the changed ns only.")))

;; =============================================================================
;; Public API — predict-edit-effect
;; =============================================================================

(defn predict-edit-effect
  "Edit-time oracle: predict the reload-cascade impact of a proposed carto
   edit BEFORE it is applied.

   Inputs
   ------
   `intent` map:
     :qn               (required) qualified name of the form being edited.
     :op               (optional) explicit op classifier; one of the
                       `classify-op` keywords. When absent, derived from
                       :proposed-content + the current snippet body.
     :proposed-content (optional) new form text. When supplied alongside
                       a current snippet, drives op classification.

   `project-id` : carto scope (string) — passed through to the KG facade
                  so cross-project resolution behaves as in the rest of the
                  carto read path.

   `opts` : optional override map (testing seam):
     :resolver               cp/ISnippetResolver to use (default
                             `cq/default-resolver`).
     :edges-fn               2-arity (ids, scope) → `{id [edges]}` map.
     :entry-fn               1-arity id → snippet entry map.
     :poisoning-protocols    vec of qns to use for the static poison
                             cascade (default `default-poisoning-protocols`).

   Output
   ------
   `{:edit-effect-oracle
     {:proposed-edit {:qn :op}
      :predicts {:form-type
                 :defrecord-impacts        ;; #{qns…}
                 :impl-count               ;; int
                 :reload-safe?             ;; reload-all safe?
                 :reload-individual-safe?  ;; (require :reload) safe?
                 :poison-cascade           ;; vec of proto qns
                 :recovery                 ;; str
                 :recommendation}}}`

   The shape matches the kanban-spec sketch
   plus three extras (`:form-type`, `:impl-count`, `:reload-individual-safe?`,
   `:recommendation`) that surface the asymmetry between `:reload-all`
   (poisons) and `:reload` / carto write-form (safe)."
  ([intent] (predict-edit-effect intent nil))
  ([intent project-id] (predict-edit-effect intent project-id {}))
  ([{:keys [qn op proposed-content] :as _intent}
    project-id
    {:keys [resolver edges-fn entry-fn poisoning-protocols]
     :or   {resolver             cq/default-resolver
            edges-fn             batch-get-edges-to
            entry-fn             get-entry-by-id
            poisoning-protocols  default-poisoning-protocols}}]
   (let [resolved   (rescue nil
                      (cp/resolve-qn resolver qn project-id))
         snippet    (:snippet resolved)
         form-type  (or (form-type-of snippet) "unknown")
         protocol?  (= "defprotocol" form-type)
         current    (:content snippet)
         op'        (or op
                        (when (and protocol? proposed-content current)
                          (classify-op current proposed-content))
                        (if protocol? :replace-defprotocol :edit-non-protocol))
         impacts    (if protocol?
                      (find-impls-of-protocol qn project-id
                                              {:resolver resolver
                                               :edges-fn edges-fn
                                               :entry-fn entry-fn})
                      #{})
         impl-count (count impacts)
         poison     (if protocol? (vec poisoning-protocols) [])
         reload-all-safe?        (not protocol?)
         reload-individual-safe? true   ;; carto write-form / `:reload` always safe
         recovery   (if reload-all-safe? in-place-recovery reload-all-recovery)
         rec        (build-recommendation {:protocol?  protocol?
                                           :impl-count impl-count})]
     {:edit-effect-oracle
      {:proposed-edit {:qn qn :op op'}
       :predicts      {:form-type               (keyword form-type)
                       :defrecord-impacts       impacts
                       :impl-count              impl-count
                       :reload-safe?            reload-all-safe?
                       :reload-individual-safe? reload-individual-safe?
                       :poison-cascade          poison
                       :recovery                recovery
                       :recommendation          rec}}})))

;; =============================================================================
;; Write-path warning helper
;;
;; Shape designed to be drop-in compatible with the carto-resolve interceptor
;; (see hive-carto.artisan.carto.apply.interceptors) — when a future hook fires
;; the oracle on :before :file/write, the result of `oracle-warning` can be
;; merged into `[:coeffects :carto-oracle-warning]` directly.
;; =============================================================================

(defn oracle-warning
  "Wrap a `predict-edit-effect` prediction into a warning event payload.

   Returns nil when the prediction reports `:reload-safe? true` AND empty
   `:defrecord-impacts` — there is nothing to warn about.

   Otherwise returns:
     {:type        :carto/edit-effect-warning
      :severity    :warning|:critical
      :qn          str
      :op          kw
      :prediction  <embedded predicts map>}"
  [prediction]
  (let [{:keys [proposed-edit predicts]}
        (:edit-effect-oracle prediction)
        {:keys [reload-safe? defrecord-impacts poison-cascade]} predicts]
    (when (or (false? reload-safe?)
              (seq defrecord-impacts)
              (seq poison-cascade))
      {:type       :carto/edit-effect-warning
       :severity   (if (and (seq defrecord-impacts) (seq poison-cascade))
                     :critical
                     :warning)
       :qn         (:qn proposed-edit)
       :op         (:op proposed-edit)
       :prediction predicts})))
