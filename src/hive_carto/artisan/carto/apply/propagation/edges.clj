;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.edges
  ":carto/edges-dirty: re-derive one file's changed fns' outgoing KG edges.

     Collect   a FRESH single-file clj-kondo analysis (`common/fresh-file-analysis`)
               and, once per write, the CACHED project protocol impls
     Promote   `common/callees-from-usages`, the impls filter (pure)
     Boundary  `store/remove-carto-edges-for-node!` / `store/add-carto-edge!`

   Ports (a map, injected by the propagation façade so its seams hold):

     :resolve-entry-id     (fn [qualified-name pid] -> entry id | nil)
     :refresh-implements!  (fn [entry-id file-ns fn-name pid impls])
     :lsp-data             (fn [pid] -> {:var-defs :call-graph} | nil), never
                           triggers an analysis run"
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.artisan.carto.apply.propagation.store :as store]
            [hive-carto.carto-editing.projection-lock :as plock]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.scan.proto-source :as proto-source]
            [hive-dsl.result :refer [rescue]]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

(defn project-impls
  "Protocol impls of the project from the cached analysis `lsp-data` answers
   for `pid`, or nil. Resolved ONCE per write, not per changed fn."
  [lsp-data pid]
  (rescue nil
    (when-let [var-defs (seq (:var-defs (lsp-data pid)))]
      (:impls (proto-source/proto-graph var-defs)))))

(defn refresh-implements-edges!
  "Refresh one changed fn's :implements edges from the project's protocol
   `impls` (`project-impls`, resolved once per write). Best-effort - no-ops
   when no cached analysis exists (protocol-membership changes are rare and
   the periodic scan reconciles them regardless).

   The graph comes from `proto-source/proto-graph`, the same source-derived
   reader the scan uses, so an incremental refresh cannot reintroduce the
   record-x-protocol cross join a full scan just replaced. `resolve-entry-id`
   maps a protocol qn to its snippet id."
  [resolve-entry-id entry-id file-ns fn-name pid impls]
  (rescue nil
    (let [fn-impls (filter #(and (= (str (:impl-ns %)) file-ns)
                                 (= (str (:impl-name %)) fn-name))
                           impls)]
      (when (seq fn-impls)
        (store/remove-carto-edges-for-node! entry-id :implements :outgoing)
        (doseq [impl fn-impls]
          (let [proto-qname (str (:protocol-ns impl) "/" (:protocol-name impl))
                proto-id    (resolve-entry-id proto-qname pid)]
            (when proto-id
              (store/add-carto-edge! {:from       entry-id
                                      :to         proto-id
                                      :relation   :implements
                                      :scope      pid
                                      :confidence 1.0}))))))))

(defn- short-name
  "The unqualified name of `fn-name` (the part after the last `/`)."
  [fn-name]
  (let [i (str/last-index-of (str fn-name) "/")]
    (if i (subs (str fn-name) (inc i)) (str fn-name))))

(defn- refresh-fn-edges!
  "Replace one changed fn's outgoing edges in a single transaction."
  [{:keys [resolve-entry-id]} usages file-ns pid impls fn-name]
  (let [short (short-name fn-name)]
    (when-let [entry-id (resolve-entry-id (str file-ns "/" short) pid)]
      (let [fn-impls (seq (filter #(and (= (str (:impl-ns %)) file-ns)
                                       (= (str (:impl-name %)) short)) @impls))
            callees (for [{:keys [ns fn]} (common/callees-from-usages usages file-ns short)
                          :let [id (resolve-entry-id (str ns "/" fn) pid)]
                          :when id]
                      {:from entry-id :to id :relation :depends-on :scope pid :confidence 0.9})
            protocols (for [{:keys [protocol-ns protocol-name]} fn-impls
                            :let [id (resolve-entry-id (str protocol-ns "/" protocol-name) pid)]
                            :when id]
                        {:from entry-id :to id :relation :implements :scope pid :confidence 1.0})]
        (store/add-carto-edges! (vec (concat callees protocols)) entry-id
                                (cond-> [:depends-on] fn-impls (conj :implements)))))))

(defn refresh-edges!
  "Re-analyze `file` and rewrite the outgoing edges of each of `changed-fns`
   (qualified or not). Runs holding FILE's projection lock, so it is ordered
   against every other re-projection of the file. Throws what the lock or a
   store throws; the façade's handler owes the file on failure."
  [{:keys [file changed-fns scope project-id] :as _event} {:keys [lsp-data] :as ports}]
  (plock/with-projection-locks* [(str file)]
    (fn []
      (let [pid       (carto-config/owner-scope-of-file (or scope project-id) file)
            analysis  (common/fresh-file-analysis file)
            usages    (:var-usages analysis)
            file-ns   (or (some-> (:namespace-definitions analysis) first :name str)
                          (some-> usages first :from str))
            ;; ONE cached-analysis read per write (not per changed fn),
            ;; and only once some changed fn actually resolves.
            impls     (delay (project-impls lsp-data pid))]
        (when (and (seq usages) (seq file-ns))
          (doseq [fn-name changed-fns]
            (refresh-fn-edges! ports usages file-ns pid impls fn-name)))
        (log/info "Carto edges-dirty complete:" file (count changed-fns) "functions updated")))))

(def ^:private Port
  [:fn {:gen/return (constantly nil)} ifn?])

(def ProtoImpl
  [:map [:impl-ns :any] [:impl-name :any] [:protocol-ns :any] [:protocol-name :any]])

(m/=> project-impls [:=> [:cat Port :any] [:maybe [:sequential ProtoImpl]]])

(m/=> refresh-implements-edges! [:=> [:cat Port :any :string :string :any [:maybe [:sequential ProtoImpl]]] :nil])

(m/=> refresh-edges! [:=> [:cat [:map [:file :any]
                                 [:changed-fns {:optional true} [:maybe [:sequential :string]]]
                                 [:scope {:optional true} [:maybe :string]]
                                 [:project-id {:optional true} [:maybe :string]]]
                           [:map [:resolve-entry-id Port] [:refresh-implements! Port] [:lsp-data Port]]]
                      :nil])
