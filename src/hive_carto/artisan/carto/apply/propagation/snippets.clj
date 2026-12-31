;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.snippets
  ":carto/snippet-stale: supersede the changed forms' snippets, purge the
   explicitly deleted occurrences, then reconcile the other rows' line tags.

     Collect   the post-write outline and the prior rows (`:query-entries`)
     Promote   `deletion-victims` selects only rows proven to be a deleted
               form (pure over the rows it is handed)
     Boundary  `store/purge-entry!`, `store/add-memory-entry-with-supersede!`
               and the injected `:reconcile` pass

   Ports (a map, injected by the propagation façade):

     :query-entries  (fn [tags project-id & {:keys [limit]}] -> [entry])
     :reconcile      (fn [{:file-path :ns-name :forms :project-id :skip-qns}]
                       -> reconcile counts)"
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.artisan.carto.apply.propagation.store :as store]
            [hive-carto.carto-editing.projection-lock :as plock]
            [hive-carto.cartography.config :as carto-config]
            [hive-dsl.result :refer [rescue-log]]
            [hive-spi.log.ports :as log]
            [malli.core :as m]))

(defn- tag-value
  "Return the value for string tag `prefix` (for example, `line:`)."
  [prefix tags]
  (some (fn [tag]
          (when (and (string? tag) (str/starts-with? tag prefix))
            (subs tag (count prefix))))
        tags))

(defn- entry-line
  "Return an indexed snippet's source line tag as an integer, if present."
  [entry]
  (some-> (tag-value "line:" (:tags entry)) parse-long))

(defn- victims-of
  "Promote: the rows among `entries` (the qn's rows) proven to represent the
   deleted form. A deletion with `:deleted-lines` must match the pre-delete
   start-line tag; without coordinate evidence only an unambiguous one-row
   lookup qualifies."
  [entries {:keys [deleted-lines]}]
  (let [start-line (first deleted-lines)]
    (cond
      (and (integer? start-line) (seq entries))
      (filterv #(= start-line (entry-line %)) entries)

      (= 1 (count entries))
      entries

      :else
      [])))

(defn- deletion-victims
  "Select only the carto rows proven to represent one deleted form.

   A deletion with `:deleted-lines` must match the pre-delete start-line tag.
   Without coordinate evidence, purge only an unambiguous one-row qn lookup."
  [query-entries project-id {:keys [qn] :as deleted-form}]
  (let [entries (when-not (str/blank? qn)
                  (vec (query-entries ["carto" (str "qn:" qn)]
                                      project-id :limit 100)))]
    (victims-of entries deleted-form)))

(defn- purge-deleted-snippets!
  [query-entries project-id deleted-forms]
  (doseq [deleted-form (or deleted-forms [])]
    (try
      (doseq [{:keys [id]} (deletion-victims query-entries project-id deleted-form)]
        (store/purge-entry! id))
      (catch Exception e
        (log/debug "Carto snippet-stale: deleted snippet purge failed for"
                   (:qn deleted-form) ":" (ex-message e))))))

(defn- supersede-form!
  "Supersede the snippet of one changed form `qname` from the post-write
   outline; per-form failures are logged and swallowed."
  [query-entries {:keys [project-id file-path outline-ns form-index]} qname]
  (try
    (if-let [[parsed-ns fn-name] (common/parse-qualified-name qname)]
      (let [form    (get form-index fn-name)
            ns-name (or parsed-ns outline-ns)]
        (if form
          (let [existing (first (query-entries
                                 ["carto" (str "qn:" qname)]
                                 project-id :limit 1))
                old-id   (:id existing)
                content  (common/form->entry-content form)
                tags     (common/form->tags ns-name form file-path)]
            (store/add-memory-entry-with-supersede!
             {:qn           qname
              :content      content
              :tags         tags
              :project-id   project-id
              :old-entry-id old-id})
            (log/debug "Carto snippet-stale: superseded" qname
                       (if old-id (str "(old " old-id ")") "(new)")))
          (log/debug "Carto snippet-stale: form not found in outline:" qname)))
      (log/debug "Carto snippet-stale: unqualified name skipped:" qname))
    (catch Exception e
      (log/debug "Carto snippet-stale: per-form failure for" qname ":"
                 (ex-message e)))))

(defn supersede!
  "Update snippets for changed forms and purge explicitly deleted occurrences,
   then reconcile every OTHER row's line tag (`:reconcile`). Returns
   {:file :forms :line-reconcile}.

   Runs holding FILE's projection lock from its outline read to its last
   snippet write, after the write and outside the file lock (lock order:
   write lock -> projection lock). Throws :carto/projection-locked when the
   lock is not acquired in time."
  [{:keys [file changed-forms deleted-forms project-id] :as _event}
   {:keys [query-entries reconcile]}]
  (plock/with-projection-locks* [(str file)]
    (fn []
      (let [file-path  (str file)
            ;; a worktree file is keyed under its worktree's scope id, never
            ;; its parent's (CARTO-PROPAGATION-OWNER-SCOPE)
            project-id (carto-config/owner-scope-of-file project-id file-path)
            outline    (common/get-outline file-path)
            forms      (:forms outline)
            outline-ns (or (:ns-name outline)
                           (some-> forms first :ns str)
                           (common/derive-ns-from-file-path file-path))
            form-index (into {} (map (fn [f] [(str (:name f)) f]) forms))
            ctx        {:project-id project-id :file-path file-path
                        :outline-ns outline-ns :form-index form-index}]
        (purge-deleted-snippets! query-entries project-id deleted-forms)
        (doseq [qname changed-forms]
          (supersede-form! query-entries ctx qname))
        (let [reconcile (when (seq forms)
                          (rescue-log "reconcile-line-tags" nil
                            (reconcile
                             {:file-path  file-path
                              :ns-name    outline-ns
                              :forms      forms
                              :project-id project-id
                              :skip-qns   changed-forms})))]
          (log/info "Carto snippet-stale complete:" file-path
                    (count changed-forms) "forms"
                    (when reconcile
                      (str "; lines reconciled " (:reconciled reconcile)
                           " of " (:drifted reconcile) " drifted")))
          (cond-> {:file file-path :forms (count changed-forms)}
            reconcile (assoc :line-reconcile reconcile)))))))

(def ^:private Port
  [:fn {:gen/return (constantly nil)} ifn?])

(m/=> supersede! [:=> [:cat [:map [:file :any]
                             [:changed-forms {:optional true} [:maybe [:sequential :string]]]
                             [:deleted-forms {:optional true}
                              [:maybe [:sequential [:map [:qn {:optional true} [:maybe :string]]
                                                    [:deleted-lines {:optional true} [:maybe [:sequential :int]]]]]]]
                             [:project-id {:optional true} [:maybe :string]]]
                       [:map [:query-entries Port] [:reconcile Port]]]
                  [:map [:file :string] [:forms [:int {:min 0}]]
                   [:line-reconcile {:optional true} :any]]])
