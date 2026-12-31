(ns hive-carto.cartography.handlers.scan-state-store
  (:require [hive-dsl.result :as r]
            [clojure.edn :as edn]))

(declare find-scan-state-eid pull-scan-state-content read-scan-state-entries write-scan-state-entry! make-kg-scan-state-stub)

(defn find-scan-state-eid
  "Return the entity id holding scan-state for `project-id`, or nil."
  [query-fn project-id]
  (query-fn '[:find ?e .
              :in $ ?pid
              :where [?e :carto.scan-state/project-id ?pid]]
            project-id))

(defn pull-scan-state-content
  "Pull persisted content for `eid` into the carto-facade-shaped entry."
  [pull-fn eid]
  (let [pulled (pull-fn '[:carto.scan-state/content
                          :carto.scan-state/updated-at]
                        eid)]
    {:id      eid
     :content (:carto.scan-state/content pulled)}))

(defn read-scan-state-entries
  "Stub :query implementation: project-id → [entry] (empty when missing).
   The carto-facade contract returns a sequential collection — never nil —
   so callers can `(first ...)` without case-splitting."
  [{:keys [query pull]} project-id]
  (or (r/rescue nil
        (when-let [eid (find-scan-state-eid query project-id)]
          [(pull-scan-state-content pull eid)]))
      []))

(defn read-scan-states
  "Every PERSISTED scan-state row as {project-id state}, read through
   `query-fn` (the resolved :carto-slot query). The registry a sweep over all
   remembered scopes needs: `find-scan-state-eid` answers one project-id, this
   answers them all. A row whose content does not read as an EDN map is
   skipped, never guessed at. Never throws; {} when the query fails."
  [query-fn]
  (into {}
        (keep (fn [[pid content]]
                (let [state (r/rescue nil (edn/read-string (str content)))]
                  (when (and (string? pid) (map? state))
                    [pid state]))))
        (r/rescue []
          (query-fn '[:find ?pid ?content
                      :where
                      [?e :carto.scan-state/project-id ?pid]
                      [?e :carto.scan-state/content ?content]]))))

(defn write-scan-state-entry!
  "Stub :add! implementation: upsert via :db.unique/identity on project-id.
   Transaction errors propagate to persist-state! so the claim cannot submit."
  [{:keys [transact]} {:keys [project-id content]}]
  (transact [{:carto.scan-state/project-id project-id
              :carto.scan-state/content    content
              :carto.scan-state/updated-at (java.util.Date.)}]))

(defn make-kg-scan-state-stub
  "Pure builder: resolved-kg-fns map → carto-facade-shaped stub.
   :delete! is a no-op because :db.unique/identity makes upsert idempotent."
  [kg-fns]
  {:query   (fn [{:keys [project-id]}]
              (read-scan-state-entries kg-fns project-id))
   :add!    (fn [entry]
              (write-scan-state-entry! kg-fns entry))
   :delete! (fn [_eid] nil)})

(defn rollback-claim!*
  "Compensate a failed claim through KG ports. Only the matching scan-id may
   be removed; restore the previous row when there was one. A failed transact
   propagates so the caller cannot pretend the durable slot is clear."
  [{:keys [query pull transact]} project-id scan-id previous]
  (when-let [eid (find-scan-state-eid query project-id)]
    (let [stored (some-> (pull-scan-state-content pull eid) :content edn/read-string)]
      (when (= scan-id (:scan-id stored))
        (if previous
          (transact [{:db/id eid
                      :carto.scan-state/content (pr-str previous)
                      :carto.scan-state/updated-at (java.util.Date.)}])
          (transact [[:db.fn/retractEntity eid]]))))))
