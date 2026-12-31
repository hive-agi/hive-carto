;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.sync-reconcile
  "Changed-file reconciliation after an incremental scan: derive the
   authoritative qn set per namespace from parsed outlines, retract stale
   snippet rows, then retract their Carto-slot edges. The effectful
   collaborators (outline, retractors) are injected; the default wiring
   lives in reconcile-changed-files!."
  (:require [clojure.string :as str]
            [hive-carto.cartography.handlers.scan-state :as sstate]
            [hive-carto.cartography.reconcile :as reconcile]
            [hive-carto.cartography.reconcile.edges :as reconcile-edges]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-dsl.result :as r]
            [hive-carto.structural :as structural]))

(defn- valid-carto-form-name?
  "Return true for form names accepted by scan.collect."
  [form-name]
  (let [form-name (some-> form-name str)]
    (and (some? form-name)
         (not (str/blank? form-name))
         (not (str/includes? form-name "^"))
         (not (str/includes? form-name " ")))))

(defn- outline->keep-qns
  "Return [namespace #{current-qn ...}] for a parsed outline, else nil.
   An empty qn set is retained as an authoritative result. Qn synthesis
   matches the index writers (`digest/form->qn`) so head-qualified
   registration entries are kept, not retracted as stale."
  [file outline]
  (when (and (map? outline)
             (not (:error outline))
             (contains? outline :forms))
    (let [file->ns (sstate/resolvef 'hive-carto.carto-editing.bridges/file-path->ns-name)
          ns-name  (or (some-> (:ns outline) str)
                       (when file->ns (r/rescue nil (file->ns file))))]
      (when-not (str/blank? ns-name)
        [ns-name
         (into #{}
               (keep (fn [form]
                       (when (valid-carto-form-name? (:name form))
                         (digest/form->qn ns-name form))))
               (:forms outline))]))))

(defn- live-outline
  "Return the structural outline for file, or nil when it cannot be read."
  [file]
  (r/rescue nil (structural/outline {:file file})))

(defn- clean-incremental-scan?
  "Return true when an incremental scan is complete enough to reconcile."
  [result]
  (and (map? result)
       (empty? (:errors result))
       (not (:needs-rescan result))
       (not (:aborted? result))))

(defn reconcile-changed-files!*
  "Testable changed-file reconciliation.

   After a clean incremental scan, derive the current qn set per namespace
   from each parsed outline UNIONED with the qns the scan itself minted for
   that file (`:file-qns` of the scan result: var-def rows such as protocol
   methods and record constructors, which no top-level outline form names),
   retract snippet rows absent from that set, then retract every Carto-slot
   edge connected to the removed ids.

   Returns {:retracted N :edges-retracted N}, optionally with :skipped when
   no parsed outline or complete scan is available."
  [project-id files scan-result {:keys [outline-fn retract-stale! retract-edges!]}]
  (cond
    (not (clean-incremental-scan? scan-result))
    {:retracted 0 :edges-retracted 0 :skipped :scan-incomplete}

    :else
    (let [minted (or (:file-qns scan-result) {})
          ns->keep-qns
          (reduce
           (fn [acc file]
             (let [outline (when outline-fn
                             (r/rescue nil (outline-fn file)))]
               (if-let [[ns-name keep-qns] (outline->keep-qns file outline)]
                 (update acc ns-name (fnil into #{})
                         (into keep-qns (get minted file)))
                 acc)))
           {}
           files)]
      (if (empty? ns->keep-qns)
        {:retracted 0 :edges-retracted 0 :skipped :no-authoritative-outline}
        (let [snippet-result (or (r/rescue nil
                                  (retract-stale! project-id ns->keep-qns))
                                 {:retracted 0 :retracted-ids []})
              stale-ids     (vec (or (:retracted-ids snippet-result) []))
              edge-result   (if (seq stale-ids)
                              (or (r/rescue nil
                                    (retract-edges! project-id stale-ids))
                                  {:retracted 0})
                              {:retracted 0})]
          {:retracted       (or (:retracted snippet-result) 0)
           :edges-retracted (or (:retracted edge-result) 0)
           :namespaces      (->> (keys ns->keep-qns) sort vec)})))))

(defn reconcile-changed-files!
  "Reconcile stale snippets and edges after an incremental file scan."
  [project-id files scan-result]
  (reconcile-changed-files!*
   project-id files scan-result
   {:outline-fn      live-outline
    :retract-stale!  reconcile/retract-stale-by-ns!
    :retract-edges!  reconcile-edges/retract-node-edges!}))
