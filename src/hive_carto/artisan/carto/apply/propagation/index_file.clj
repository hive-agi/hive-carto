;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.index-file
  "The Clojure arm of single-file indexing, as one Collect / Promote /
   Boundary pipeline with O(1) store round-trips per file.

     Collect   the file's outline, and EVERY prior carto row of the file in
               one query (`:prior-rows`), folded to qn -> prior ids.
     Promote   pure: the named target forms -> canonical-id entries plus the
               supersede pairs (new id -> prior non-canonical id).
     Boundary  one `:index-entries!` batch (batch embed, concurrent upserts),
               then the :supersedes edges in one KG write (`:add-edges!`),
               then, for an incremental pass, `:reconcile`.

   Every collaborator is a port in the `ports` map, so the pipeline is
   tested with plain fns. `propagation/clojure-index-ports` wires the
   defaults.

   Ports:
     :outline        (fn [file-path]) -> {:ns-name :forms} | nil
     :prior-rows     (fn [file-path project-id]) -> [row]   (rows carry :id :tags)
     :index-entries! (fn [entries]) -> [id-or-nil], positional
     :add-edges!     (fn [edge-maps]) -> any
     :content-hash   (fn [content]) -> hash | nil              (optional)
     :scope-tags     (fn [tags project-id]) -> tags            (optional)
     :reconcile      (fn [{:file-path :ns-name :forms :project-id :skip-qns}])
                     -> line-reconcile map                     (optional)
     :derive-ns      (fn [file-path]) -> ns-name | nil         (optional)
     :move-rows!     (fn [[{:id :project-id :tags}]]) -> [result-or-nil],
                     positional, a position-only write   (optional)
     :rows-by-ids    (fn [ids]) -> [row] with :content       (optional)

   Prior rows carry :content-hash; a form whose row it matches is skipped or
   moved instead of written (`plan-actions`)."
  (:require [clojure.string :as str]
            [hive-carto.artisan.carto.apply.propagation.common :as common]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.tags :as scan-tags]
            [hive-dsl.result :refer [rescue-log]]
            [hive-spi.log.ports :as log]
            [malli.core :as m]
            [hive-carto.cartography.scan.entry :as scan-entry]))

;; =============================================================================
;; Collect
;; =============================================================================

(defn outline-ns
  "The namespace an outline's forms belong to."
  [outline file-path derive-ns]
  (or (:ns-name outline)
      (some-> (:forms outline) first :ns str)
      (when derive-ns (derive-ns file-path))))

(defn target-forms
  "The NAMED forms this pass writes: every named form, or only those whose
   name is in `stale-forms` when that is given."
  [forms stale-forms]
  (let [stale-set (when (seq stale-forms) (set stale-forms))]
    (filterv (fn [f] (and (:name f)
                          (or (nil? stale-set) (contains? stale-set (:name f)))))
             forms)))

(defn prior-ids-by-qn
  "Fold prior rows to {qn [id ...]}, in row order. Rows without a qn tag or
   an id are ignored."
  [rows]
  (reduce (fn [acc row]
            (let [qn (scan-tags/extract-tag "qn:" (:tags row))
                  id (:id row)]
              (if (and qn id)
                (update acc qn (fnil conj []) (str id))
                acc)))
          {}
          rows))

;; =============================================================================
;; Promote (pure)
;; =============================================================================

(defn prior-for
  "The prior row a write of `qn` supersedes: a prior id other than the
   canonical one when the file holds such a row, else the canonical one
   (which yields no edge), else nil."
  [prior-ids canonical]
  (or (first (remove #(= % canonical) prior-ids))
      (first prior-ids)))

(defn plan-entries
  "Pure plan: one {:qn :entry :old-id} per named target form, in outline
   order. `:entry` is the snippet row as the store receives it, at the
   canonical (qn, project-id) id."
  [{:keys [ns-name forms file-path project-id prior content-hash scope-tags]}]
  (mapv (fn [form]
          (let [qn        (digest/form->qn ns-name form)
                content   (common/form->entry-content form)
                ;; file-path is required: a row minted without a `file:` tag
                ;; is unreachable by the file-scoped retraction sweep.
                tags      (common/form->tags ns-name form file-path)
                canonical (cid/canonical-id qn project-id)
                c-hash    (when content-hash (content-hash content))]
            {:qn     qn
             :old-id (prior-for (get prior qn) canonical)
             :entry  (cond-> {:id         canonical
                              :type       "snippet"
                              :content    content
                              :tags       (if scope-tags
                                            (scope-tags tags project-id)
                                            (vec tags))
                              :duration   "long"
                              :project-id project-id}
                       c-hash (assoc :content-hash c-hash))}))
        forms))

(defn supersede-edges
  "Pure: the :supersedes edge maps for a plan and the ids the store
   answered, positionally. No edge for a failed write or a self-upsert."
  [plan ids project-id]
  (into []
        (keep (fn [[{:keys [old-id]} new-id]]
                (when (and new-id old-id (not= (str new-id) (str old-id)))
                  {:from       (str new-id)
                   :to         (str old-id)
                   :relation   :supersedes
                   :scope      project-id
                   :confidence 1.0})))
        (map vector plan ids)))

(defn last-wins
  "Pure: `plan` with one entry per qn, the LAST definition of a qn the file
   holds, as a full scan keeps it (`scan.collect/forms->entries`), in the
   order of those last definitions."
  [plan]
  (let [last-at (into {} (map-indexed (fn [i p] [(:qn p) i])) plan)]
    (into [] (keep-indexed (fn [i p] (when (= i (get last-at (:qn p))) p))) plan)))

(defn plan-actions
  "Pure: each plan entry with the :action its row needs against the prior
   rows `prior-by-id` (id -> row): :skip when the row already holds it
   (`scan.entry/delta-class` :same), :move when only its `line:` tag
   differs, :write otherwise. Content is compared exactly: a row without
   :content is written, never judged by the whitespace-collapsing hash."
  [plan prior-by-id]
  (mapv (fn [{:keys [entry] :as p}]
          (assoc p :action (case (scan-entry/delta-class entry (get prior-by-id (:id entry))
                                                         {:require-content? true})
                             :same  :skip
                             :moved :move
                             :write)))
        plan))

(defn settle-moves
  "Pure: `actions` with every :move whose result in `move-results` (positional
   over the :move entries) is nil turned into a :write."
  [actions move-results]
  (let [failed (into #{}
                     (keep-indexed (fn [i p] (when (nil? (get move-results i))
                                               (get-in p [:entry :id]))))
                     (filter #(= :move (:action %)) actions))]
    (mapv (fn [p] (if (and (= :move (:action p)) (contains? failed (get-in p [:entry :id])))
                    (assoc p :action :write)
                    p))
          actions)))

(defn action-ids
  "Pure: the id per planned form, positionally: the next of `written-ids` for
   a :write, the canonical id for a :skip or :move."
  [actions written-ids]
  (first
   (reduce (fn [[ids pending] p]
             (if (= :write (:action p))
               [(conj ids (first pending)) (rest pending)]
               [(conj ids (get-in p [:entry :id])) pending]))
           [[] (seq written-ids)]
           actions)))

(defn indexed-rows
  "Pure: {:qn :entry-id} per planned form, positionally matched to `ids`."
  [plan ids]
  (mapv (fn [{:keys [qn]} id] {:qn qn :entry-id id})
        plan
        (concat ids (repeat nil))))

(defn status
  "Pure: the status map for a completed pass. A whole-file pass that names no
   form is `:ok? false` (barren); a failed form is reported by qn."
  [{:keys [file-path project-id forms indexed stale-forms reconcile]}]
  (let [failed  (filterv (comp nil? :entry-id) indexed)
        barren? (and (empty? stale-forms) (empty? indexed))]
    (cond-> {:ok?             (and (empty? failed) (not barren?))
             :mode            :single-file
             :file            file-path
             :scope           project-id
             :forms-indexed   (- (count indexed) (count failed))
             :forms-attempted (count indexed)}
      reconcile
      (assoc :line-reconcile reconcile)

      barren?
      (assoc :error
             (str "Single-file indexing named no form in " file-path
                  ". The Clojure outliner offered " (count forms)
                  " form(s), none with a name, and no language tier claims"
                  " this extension. The file is on disk; its declarations"
                  " are NOT resolvable by qn."))

      (seq failed)
      (assoc :error (str "Single-file indexing failed for "
                         (count failed) " form(s): "
                         (str/join ", " (map :qn failed)))))))

(defn failure
  "Pure: the status map of a pass that wrote nothing."
  [file-path project-id error]
  {:ok?             false
   :mode            :single-file
   :file            file-path
   :scope           project-id
   :forms-indexed   0
   :forms-attempted 0
   :error           error})

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- write-entries!
  "One batch write. A batch that throws answers nil for every entry, so each
   form is reported failed by qn rather than the pass throwing."
  [index-entries! entries]
  (if (empty? entries)
    []
    (try
      (vec (index-entries! entries))
      (catch Exception e
        (log/error "Carto re-scan batch write failed:" (count entries)
                   "entries" (ex-message e))
        (vec (repeat (count entries) nil))))))

(defn- write-edges!
  [add-edges! edges]
  (when (seq edges)
    (try
      (add-edges! edges)
      (catch Exception e
        (log/debug "Supersede edge creation failed:" (ex-message e))))))

(defn- move-rows!
  "Positional position writes for the :move actions, each against its prior
   row in `prior-by-id`; all nil without a port or when the batch throws."
  [move-rows! moves prior-by-id]
  (cond
    (empty? moves) []
    (nil? move-rows!) (vec (repeat (count moves) nil))
    :else (try
            (vec (move-rows! (mapv (fn [{:keys [entry]}]
                                     (scan-entry/position-update
                                      entry (get prior-by-id (str (:id entry)))))
                                   moves)))
            (catch Exception e
              (log/debug "Carto re-scan position write failed:" (ex-message e))
              (vec (repeat (count moves) nil))))))

(defn- rows-by-id
  "{id -> row} of the prior rows at the plan's canonical ids: read through
   the optional `:rows-by-ids` port (fn [ids] -> rows), whose rows carry
   :content, else the file's `rows` as `:prior-rows` answered them. A port
   that throws falls back to `rows`."
  [rows-by-ids plan rows]
  (into {} (map (juxt (comp str :id) identity))
        (or (when rows-by-ids
              (try (rows-by-ids (mapv (comp :id :entry) plan))
                   (catch Exception e
                     (log/debug "Carto re-scan prior-row read failed:" (ex-message e))
                     nil)))
            rows)))

(defn index-clojure-file!
  "Index the named forms of one Clojure file: Collect, Promote, Boundary.
   `stale-forms` (names) restricts the pass and turns on the line reconcile.

   A form whose prior row already holds it (same content-hash, tags covered)
   is not written; one whose row differs only in its `line:` tag gets a
   position write through the optional `:move-rows!` port
   (fn [[{:id :project-id :tags}]] -> [result-or-nil], positional), and is
   written in full when that answers nil. Only the remaining forms are
   embedded and upserted.

   Returns the status map {:ok? :mode :file :scope :forms-indexed
   :forms-attempted :forms-skipped? :forms-moved? :line-reconcile? :error?};
   :forms-skipped and :forms-moved are present only when non-zero."
  [{:keys [file-path stale-forms project-id]}
   {:keys [outline prior-rows index-entries! add-edges! content-hash
           scope-tags reconcile derive-ns] :as ports}]
  (if-let [outl (outline file-path)]
    (let [ns-name  (outline-ns outl file-path derive-ns)
          forms    (:forms outl)
          targets  (target-forms forms stale-forms)
          rows     (if (seq targets) (prior-rows file-path project-id) [])
          prior    (prior-ids-by-qn rows)
          plan     (last-wins
                    (plan-entries {:ns-name      ns-name
                                   :forms        targets
                                   :file-path    file-path
                                   :project-id   project-id
                                   :prior        prior
                                   :content-hash content-hash
                                   :scope-tags   scope-tags}))
          prior-rows-by-id (rows-by-id (:rows-by-ids ports) plan rows)
          planned  (plan-actions plan prior-rows-by-id)
          moves    (filterv #(= :move (:action %)) planned)
          actions  (settle-moves planned (move-rows! (:move-rows! ports) moves prior-rows-by-id))
          writes   (filterv #(= :write (:action %)) actions)
          ids      (action-ids actions (write-entries! index-entries! (mapv :entry writes)))
          edges    (supersede-edges plan ids project-id)
          _        (write-edges! add-edges! edges)
          indexed  (indexed-rows plan ids)
          ;; Incremental only: a whole-file pass has just rewritten every
          ;; row, so there is nothing left to reconcile.
          rec      (when (and (seq stale-forms) reconcile)
                     (rescue-log "reconcile-line-tags" nil
                       (reconcile {:file-path  file-path
                                   :ns-name    ns-name
                                   :forms      forms
                                   :project-id project-id
                                   :skip-qns   (map :qn indexed)})))
          counts   (frequencies (map :action actions))
          result   (cond-> (status {:file-path   file-path
                                            :project-id  project-id
                                            :forms       forms
                                            :indexed     indexed
                                            :stale-forms stale-forms
                                            :reconcile   rec})
                     (:skip counts) (assoc :forms-skipped (:skip counts))
                     (:move counts) (assoc :forms-moved (:move counts)))]
      (log/info "Carto re-scan complete:" file-path
                (:forms-indexed result) "forms,"
                (count writes) "written,"
                (get counts :move 0) "moved,"
                (get counts :skip 0) "unchanged,"
                (count edges) "superseded"
                (if (seq stale-forms) "(incremental)" "(full)"))
      result)
    (failure file-path project-id
             (str "Single-file indexing could not parse an outline for " file-path))))

(def ^:private Port
  "An injected collaborator fn."
  [:fn {:gen/return (constantly nil)} ifn?])

(def Row
  "A prior carto row: an id and its tags."
  [:map [:id {:optional true} :any] [:tags {:optional true} [:maybe [:sequential :any]]]])

(def PlanEntry
  "One planned write."
  [:map [:qn :string] [:old-id [:maybe :string]] [:entry :map]])

(def IndexStatus
  "The status map a single-file pass answers."
  [:map
   [:ok? :boolean]
   [:mode [:= :single-file]]
   [:file :any]
   [:scope :any]
   [:forms-indexed [:int {:min 0}]]
   [:forms-attempted [:int {:min 0}]]
   [:forms-skipped {:optional true} [:int {:min 1}]]
   [:forms-moved {:optional true} [:int {:min 1}]]
   [:line-reconcile {:optional true} :any]
   [:error {:optional true} :string]])

(def IndexPorts
  [:map
   [:outline Port] [:prior-rows Port] [:index-entries! Port] [:add-edges! Port]
   [:content-hash {:optional true} [:maybe Port]]
   [:scope-tags {:optional true} [:maybe Port]]
   [:reconcile {:optional true} [:maybe Port]]
   [:derive-ns {:optional true} [:maybe Port]]
   [:move-rows! {:optional true} [:maybe Port]]
   [:rows-by-ids {:optional true} [:maybe Port]]])

(def PlanAction
  "One planned write with the action its prior row needs."
  [:map [:qn :string] [:entry :map] [:action [:enum :skip :move :write]]])

(m/=> last-wins [:=> [:cat [:sequential PlanEntry]] [:vector PlanEntry]])

(m/=> plan-actions [:=> [:cat [:sequential PlanEntry] [:map-of :string :map]]
                    [:vector PlanAction]])

(m/=> settle-moves [:=> [:cat [:sequential PlanAction] [:sequential :any]]
                    [:vector PlanAction]])

(m/=> action-ids [:=> [:cat [:sequential PlanAction] [:sequential :any]] [:vector :any]])

(m/=> outline-ns [:=> [:cat [:maybe :map] :any [:maybe Port]] [:maybe :string]])

(m/=> target-forms [:=> [:cat [:maybe [:sequential common/OutlineForm]] [:maybe [:sequential :any]]]
                    [:vector common/OutlineForm]])

(m/=> prior-ids-by-qn [:=> [:cat [:maybe [:sequential Row]]] [:map-of :string [:vector :string]]])

(m/=> prior-for [:=> [:cat [:maybe [:sequential :string]] :any] [:maybe :string]])

(m/=> plan-entries [:=> [:cat [:map [:ns-name [:maybe :string]]
                               [:forms [:sequential common/OutlineForm]]
                               [:file-path :any]
                               [:project-id [:maybe :string]]
                               [:prior {:optional true} [:maybe [:map-of :string [:vector :string]]]]
                               [:content-hash {:optional true} [:maybe Port]]
                               [:scope-tags {:optional true} [:maybe Port]]]]
                    [:vector PlanEntry]])

(m/=> supersede-edges [:=> [:cat [:sequential [:map [:old-id {:optional true} :any]]]
                            [:sequential :any] :any]
                       [:vector [:map [:from :string] [:to :string] [:relation [:= :supersedes]]
                                 [:scope :any] [:confidence :double]]]])

(m/=> indexed-rows [:=> [:cat [:sequential [:map [:qn :any]]] [:sequential :any]]
                    [:vector [:map [:qn :any] [:entry-id :any]]]])

(m/=> status [:=> [:cat [:map [:file-path :any] [:project-id :any]
                         [:forms {:optional true} [:maybe [:sequential :any]]]
                         [:indexed [:sequential [:map [:qn :any] [:entry-id :any]]]]
                         [:stale-forms {:optional true} [:maybe [:sequential :any]]]
                         [:reconcile {:optional true} :any]]]
              IndexStatus])

(m/=> failure [:=> [:cat :any :any :string] IndexStatus])

(m/=> index-clojure-file! [:=> [:cat [:map [:file-path :string]
                                      [:stale-forms {:optional true} [:maybe [:sequential :any]]]
                                      [:project-id [:maybe :string]]]
                                IndexPorts]
                           IndexStatus])
