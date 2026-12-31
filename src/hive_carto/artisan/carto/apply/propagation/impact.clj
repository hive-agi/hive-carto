;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.impact
  ":carto/impact-warning: tell the callers of changed fns.

     Collect   callers from the KG (incoming :depends-on in the :carto slot),
               falling back to the CACHED LSP call graph
     Promote   `common/format-impact-warning` (pure)
     Boundary  dual-path piggyback delivery (`inject-piggyback-warning!`)

   Ports of `warn!` (a map, injected by the propagation façade so its golden
   seams hold):

     :resolve-entry-id  (fn [qualified-name pid] -> entry id | nil)
     :callers-via-kg    (fn [entry-id pid] -> [caller])
     :callers-via-lsp   (fn [fn-ns fn-name pid] -> [caller])
     :inject!           (fn [message])"
  (:require [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.cartography.config :as carto-config]
            [hive-dsl.result :refer [rescue rescue-log]]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

(defn find-callers-via-kg
  "Find callers of a function by traversing incoming :depends-on edges in the
   :carto SLOT (slot-first with legacy-store fallback, via
   read.edge-helpers/batch-get-edges-to). `get-entry` reads one entry by id.
   Returns [{:id str :name str :ns str}] or []."
  [get-entry entry-id project-id]
  (let [batch-to (common/resolve-fn 'hive-carto.artisan.carto.read.edge-helpers/batch-get-edges-to)]
    (if (and entry-id batch-to)
      (let [incoming   (get (or (batch-to [entry-id] project-id) {}) entry-id [])
            depends-on (filter #(= (:kg-edge/relation %) :depends-on) incoming)]
        (->> depends-on
             (keep (fn [edge]
                     (let [caller-id (:kg-edge/from edge)
                           caller    (get-entry caller-id)]
                       (when caller
                         (let [tags (:tags caller)
                               qname (common/extract-tag "qn:" tags)
                               ns-tag (common/extract-tag "ns:" tags)]
                           {:id    caller-id
                            :name  (or qname caller-id)
                            :ns    ns-tag})))))
             vec))
      [])))

(defn find-callers-via-lsp
  "Find callers of a function via the CACHED LSP call graph `lsp-data`
   answers (stale-ok; never triggers an analysis run).
   Returns [{:ns str :fn str :file str :line int}] or []."
  [lsp-data fn-ns fn-name project-id]
  (rescue []
    (if-let [call-graph (seq (:call-graph (lsp-data project-id)))]
      (common/find-callers-from-call-graph call-graph fn-ns fn-name)
      [])))

(defn inject-piggyback-warning!
  "Deliver a warning message via dual-path piggyback for transparent delivery.

   Path 1: Push directly to piggyback instruction queue so the warning
   shows up on the agent's very next MCP call (local, immediate).

   Path 2: Broadcast via hivemind shout! so remote agents on the
   backbone also receive the warning via their piggyback drain.

   Both paths are best-effort: failures are logged but never propagated."
  [message]
  ;; Path 1: Direct piggyback instruction push (local delivery)
  (try
    (when-let [push! (common/resolve-fn 'hive-mcp.channel.piggyback/push-instruction!)]
      (push! "carto-editing"
             {:type    :impact-warning
              :message message}))
    (catch Exception e
      (log/debug "Piggyback instruction push failed (non-fatal):" (ex-message e))))
  ;; Path 2: Hivemind shout (backbone delivery to remote agents)
  (try
    (when-let [shout! (common/resolve-fn 'hive-mcp.hivemind.core/shout!)]
      (shout! "carto-editing"
              :impact-warning
              {:message message
               :task    "carto-impact-warning"}))
    (catch Exception e
      (log/debug "Piggyback shout failed (non-fatal):" (ex-message e)))))

(defn warn!
  "For each changed fn of `file`: find its callers (KG first, LSP cache when
   the KG has none), format the warning and deliver it. Best-effort: any
   failure is logged and answers nil."
  [{:keys [file changed-fns scope] :as _event}
   {:keys [resolve-entry-id callers-via-kg callers-via-lsp inject!]}]
  (rescue-log "carto-impact-warning" nil
    (let [project-id (carto-config/resolve-scope-or-pwd scope)
          file-path  (str file)
          ns-name    (common/derive-ns-from-file-path file-path)]
      (doseq [fn-name changed-fns]
        (let [qualified (when ns-name (str ns-name "/" fn-name))
              ;; Strategy 1: KG-based caller lookup
              entry-id  (when qualified
                          (resolve-entry-id qualified project-id))
              kg-callers (when entry-id
                           (callers-via-kg entry-id project-id))
              ;; Strategy 2: LSP-based caller lookup (fallback if KG sparse)
              lsp-callers (when (and ns-name (empty? kg-callers))
                            (callers-via-lsp ns-name fn-name project-id))
              callers     (if (seq kg-callers) kg-callers lsp-callers)]
          (when (seq callers)
            (let [warning (common/format-impact-warning (or qualified fn-name) callers)]
              (inject! warning)
              (log/info "Carto impact-warning:" (or qualified fn-name)
                        (count callers) "callers notified"))))))))

(def ^:private Port
  [:fn {:gen/return (constantly nil)} ifn?])

(def KgCaller
  [:map [:id :any] [:name :any] [:ns [:maybe :string]]])

(def ChangeEvent
  "A propagation event: the written file and the changed fn names."
  [:map
   [:file :any]
   [:changed-fns {:optional true} [:maybe [:sequential :string]]]
   [:scope {:optional true} [:maybe :string]]])

(m/=> find-callers-via-kg [:=> [:cat Port :any :any] [:vector KgCaller]])

(m/=> find-callers-via-lsp [:=> [:cat Port :any :any :any] [:vector common/CallSite]])

(m/=> inject-piggyback-warning! [:=> [:cat :string] :any])

(m/=> warn! [:=> [:cat ChangeEvent
                   [:map [:resolve-entry-id Port] [:callers-via-kg Port]
                    [:callers-via-lsp Port] [:inject! Port]]]
             :nil])
