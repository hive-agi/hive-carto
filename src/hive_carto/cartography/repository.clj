;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository
  "Carto Repository: protocol family + datalog-backed SlotRepository.

   Ten-protocol surface over the :carto code-graph slot. SlotRepository
   implements the structural / raw-datalog / grounding / analytic / RECURSIVE
   planes directly; snippet+semantic land via the injected granular adapter; the
   TEMPORAL plane is a direct Datahike impl (repository.temporal/TemporalCartoRepo).
   Only the COMPOSED plane remains deferred (DefaultCartoAdapter returns
   :carto/capability-unsupported until composed is wired)."
  (:require [hive-dsl.result :as r]
            [hive-carto.cartography.handlers.datalog :as gate]
            [hive-carto.cartography.locator :as loc]
            [hive-carto.cartography.repository.registry :as reg]
            [hive-carto.cartography.scope :as scope]))

;; =============================================================================
;; Protocol family
;; =============================================================================

(defprotocol ICartoRepositoryRead
  (definition [this qn scope])
  (callers [this qn scope] [this qn scope relation])
  (callees [this qn scope] [this qn scope relation])
  (implements-of [this qn scope])
  (namespace-surface [this ns-name scope])
  (impact [this qn scope depth]))

(defprotocol ICartoRepositoryWrite
  (assert-edge! [this edge-row scope])
  (retract-edge! [this edge-id scope confirm])
  (transact-rows! [this tx-rows scope]))

(defprotocol ICartoRawDatalog (-query [this spec]))
(defprotocol ISnippetRead
  (locate [this qn scope])
  (namespace-snippets [this ns-name scope])
  (form-content [this entry-id]))
(defprotocol ISemanticRead
  (search-similar [this concept-text k opts])
  (similar-to-form [this entry-id k]))
(defprotocol IGroundingRead
  (grounding [this path-or-qn scope])
  (grounding-batch [this paths scope]))
(defprotocol IAnalyticRead
  (centrality [this qn scope metric])
  (community [this qn scope]))
(defprotocol ITemporalCartoRead
  (as-of [this spec tx-or-time])
  (history [this entity-id]))
(defprotocol IRecursiveTraversal (impact-recursive [this qn scope]))
(defprotocol IComposedRead
  (neighbors-ranked [this qn scope opts])
  (concept-search [this concept-text scope opts]))

;; =============================================================================
;; Gate normalization
;; =============================================================================

(defn- result<-
  "Normalize the gate's plain {:success ...} map into a hive-dsl Result.
   Gate uses :truncated (no ?)."
  [{:keys [success results result-count truncated slot error] :as m}]
  (if success
    (r/ok {:results (reg/normalize-find results)
           :result-count result-count
           :truncated truncated
           :slot slot})
    (r/err :carto/datalog-failed {:msg error :raw m})))

(defn- run-spec
  "Run a registry spec on `slot` through the read-only gate. Catches throws,
   normalizes the plain result map to a Result (no double-wrap)."
  [slot spec]
  (let [raw (try (gate/run (assoc spec :slot slot))
                 (catch Throwable t {:success false :error (.getMessage t)}))]
    (result<- raw)))

(defn- resolve-node
  "Resolve `qn` to {:entry-id :file :line} for `scope`. Uses the injected
   ILocator (qn -> file/line) and the snippet resolver (qn -> entry-id)."
  [locator qn scope]
  (let [loc-res (loc/resolve-form-location locator qn scope)
        snip    (try ((requiring-resolve 'hive-carto.carto-editing.protocols/resolve-qn)
                      @(requiring-resolve 'hive-carto.artisan.carto.read.resolve/default-resolver)
                      qn scope)
                     (catch Throwable _ nil))
        eid     (:entry-id snip)]
    (cond
      (and (r/ok? loc-res) (:entry-id (:ok loc-res)))
      (r/ok (:ok loc-res))
      eid
      (r/ok {:entry-id eid :file (:file snip) :line (:line snip)})
      :else
      (r/err :carto/qn-unresolved {:qn qn :scope scope}))))

(defn- granular-content
  "Fetch form-content via the injected `granular` ISnippetRead adapter when
   present; otherwise return the degraded marker map (definition-row stays the
   same shape either way — LSP). On a granular error/unavailable, degrade to a
   marker carrying the error rather than failing the whole definition read."
  [granular entry-id]
  (r/ok
   (if (and granular entry-id (satisfies? ISnippetRead granular))
     (let [res (form-content granular entry-id)]
       (if (r/ok? res)
         (:ok res)
         {:degraded :carto/capability-unsupported
          :reason "granular form-content unavailable"
          :error (:error res)}))
     {:degraded :carto/capability-unsupported
      :reason "form-content needs granular adapter (ISnippetRead nil)"})))

;; =============================================================================
;; SlotRepository — datalog-backed planes
;; =============================================================================

(def ^:private recursive-depth-limit
  "Depth ceiling for the OPT-IN recursive traversal. Large enough to behave as
   the transitive closure on real code graphs; bounded-bfs's frontier/total caps
   are the real protection, so this only stops a pathological infinite walk."
  100)

(defrecord SlotRepository [slot locator granular analytic-slot]
  ICartoRepositoryRead
  (callers [this qn sc] (callers this qn sc :depends-on))
  (callers [_this qn sc rel]
    (r/let-ok [csc (scope/canonical sc)
               loc (resolve-node locator qn csc)
               :let [aliases (scope/alias-set csc)]
               base (run-spec slot (reg/build-spec :callers {:node (:entry-id loc) :rel rel :scopes aliases}))
               hydra (reg/hydrate-neighbors locator (reg/edge-rows (:results base)) :from csc)]
      (r/ok hydra)))
  (callees [this qn sc] (callees this qn sc :depends-on))
  (callees [_this qn sc rel]
    (r/let-ok [csc (scope/canonical sc)
               loc (resolve-node locator qn csc)
               :let [aliases (scope/alias-set csc)]
               base (run-spec slot (reg/build-spec :callees {:node (:entry-id loc) :rel rel :scopes aliases}))
               hydra (reg/hydrate-neighbors locator (reg/edge-rows (:results base)) :to csc)]
      (r/ok hydra)))
  (implements-of [this qn sc] (callees this qn sc :implements))
  (definition [this qn sc]
    (r/let-ok [csc (scope/canonical sc)
               loc (resolve-node locator qn csc)
               :let [aliases (scope/alias-set csc)]
               cnt (run-spec slot (reg/build-spec :caller-count {:node (:entry-id loc) :scopes aliases}))
               g (grounding this (:file loc) csc)
               content (granular-content granular (:entry-id loc))]
      (r/ok [(reg/definition-row qn loc content
                                 (count (reg/edge-rows (:results cnt)))
                                 (:results g))])))
  (namespace-surface [_ ns-name sc]
    (if granular
      (r/let-ok [csc (scope/canonical sc)]
        (namespace-snippets granular ns-name csc))
      (r/err :carto/capability-unsupported
             {:cap :namespace-surface
              :reason "needs granular ISnippetRead adapter (nil — not injected)"})))
  (impact [_this qn sc depth]
    (r/let-ok [csc (scope/canonical sc)
               loc (resolve-node locator qn csc)
               :let [aliases (scope/alias-set csc)]]
      (reg/bounded-bfs
       (fn [frontier] (run-spec slot (reg/build-spec :callers-frontier {:nodes frontier :scopes aliases})))
       (:entry-id loc) depth)))

  ICartoRawDatalog
  (-query [_ spec] (run-spec slot (reg/portable-only spec)))

  ICartoRepositoryWrite
  (assert-edge! [_ edge sc]
    (r/let-ok [csc (scope/canonical sc)]
      (r/try-effect* :carto/write-failed (reg/tx-result (reg/edge->tx edge csc) slot))))
  (retract-edge! [_ eid _ confirm]
    (if (= confirm :i-mean-it)
      (r/try-effect* :carto/write-failed (reg/tx-result (reg/build-retract eid) slot))
      (r/err :carto/unconfirmed-destructive {:edge-id eid})))
  (transact-rows! [_ rows sc]
    (r/let-ok [csc (scope/canonical sc)]
      (r/try-effect* :carto/write-failed (reg/tx-result (reg/rows->tx rows csc) slot))))

  IGroundingRead
  (grounding [_ p sc]
    (r/let-ok [csc (scope/canonical sc)]
      (run-spec slot (reg/build-spec :grounding {:path p :scope csc}))))
  (grounding-batch [_ ps sc]
    (r/let-ok [csc (scope/canonical sc)]
      (run-spec slot (reg/build-spec :grounding-batch {:paths ps :scope csc}))))

  IAnalyticRead
  (centrality [_ qn sc metric]
    (r/let-ok [csc (scope/canonical sc)
               loc (resolve-node locator qn csc)]
      (run-spec (or analytic-slot :default)
                (reg/build-spec :centrality {:node (:entry-id loc) :metric metric}))))
  (community [_ qn sc]
    (r/let-ok [csc (scope/canonical sc)
               loc (resolve-node locator qn csc)]
      (run-spec (or analytic-slot :default)
                (reg/build-spec :community {:node (:entry-id loc)}))))

  IRecursiveTraversal
  ;; Opt-in deep traversal: the same bounded-bfs as `impact`, but walked to the
  ;; recursive depth ceiling so it returns the (cap-protected) transitive closure
  ;; of callers — recursion is its own plane because that fan-out is expensive.
  (impact-recursive [_ qn sc]
    (r/let-ok [csc (scope/canonical sc)
               loc (resolve-node locator qn csc)
               :let [aliases (scope/alias-set csc)]]
      (reg/bounded-bfs
       (fn [frontier] (run-spec slot (reg/build-spec :callers-frontier {:nodes frontier :scopes aliases})))
       (:entry-id loc) recursive-depth-limit))))

(defn ->slot-repository
  "Construct a bare SlotRepository (read/write/datalog/grounding/analytic).

   `slot` is the EDGE slot (callers/callees/grounding/raw datalog — typically
   :carto). `:analytic-slot` is the SEPARATE slot holding the precomputed
   :synth/* analytic plane (centrality/community), which lives in :default
   (Datahike, keyed by :synth/node-id) — NOT the carto edge slot. Defaults to
   :default; override only if the synth plane is materialized elsewhere."
  [slot {:keys [locator granular analytic-slot]}]
  (->SlotRepository slot (or locator (loc/kg-locator)) granular
                    (or analytic-slot :default)))
