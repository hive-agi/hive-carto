;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.snippet-gc
  "Garbage-collect the carto rows of worktree scopes whose worktree is gone.

   A worktree scan writes its rows under `<parent-id>@<encoded branch>`.
   Nothing removes them when the worktree is deleted outside the worktree
   port's `leave!`, so they accumulate. A sweep:

     Collect   candidate scope ids (`ICandidateSource`)
     Promote   `plan`: each worktree scope id -> :dead | :live | :unknown
               through `IBranchLiveness`
     Boundary  `sweep!`: `purge/purge-scope!` on every :dead scope

   Only :dead is purged. :unknown (the parent checkout cannot be located,
   git cannot be read) is kept. Dry-run is the default; applying requires
   `:i-mean-it true`.

   Two more kinds of scope to purge, and the copy that comes before it:

     gone-dir  A scope id that is an absolute path names a checkout by its
               directory. Once that directory is gone nothing can scan it
               again, so its rows are dead weight in the vector store (on
               2026-11-18 these held 2.03M of 5.36M carto points, ~40% of
               qdrant's RAM). Judged by the `:gone-dir?` predicate a caller
               passes; off unless one is passed.
     idle      A scope whose checkout still exists but has not been used for
               `:idle-ms` (`snippet-gc.idle`). Reported under :idle, evicted
               only with `:evict-idle? true`. A scan rebuilds it.
     archive   Every purge is preceded by `worktree.archive/archive-scope!`
               (rows with content + edges, read back before it counts). A
               scope whose copy fails is reported and NOT purged: a dead
               scope's rows are still a corpus worth keeping."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.snippet-gc.checkouts :as checkouts]
            [hive-carto.cartography.snippet-gc.idle :as idle]
            [hive-carto.cartography.worktree :as wt]))

;; =============================================================================
;; Schemas
;; =============================================================================

(def Verdict [:enum :dead :live :unknown])

(def PlanRow
  [:map
   [:scope-id :string]
   [:parent-id :string]
   [:branch :string]
   [:verdict Verdict]
   [:reason {:optional true} [:enum :gone-dir]]])

(def Plan
  [:map
   [:dead [:vector PlanRow]]
   [:live [:vector PlanRow]]
   [:unknown [:vector PlanRow]]
   [:ignored :int]
   [:idle {:optional true} [:vector idle/IdleRow]]])

;; =============================================================================
;; Ports
;; =============================================================================

(defprotocol ICandidateSource
  (candidate-scope-ids [this]
    "Every scope id that may own carto rows, as a collection of strings."))

(defprotocol IBranchLiveness
  (branch-verdict [this parent-id branch]
    "Is `branch` still alive for project `parent-id`? :live when a worktree of
     a checkout declaring `parent-id` holds it, :dead when every such checkout
     was read and no worktree holds it (a surviving local or remote ref does
     not count), :unknown when no checkout could be located or read."))

;; =============================================================================
;; Promote (pure)
;; =============================================================================

(defn gone-dir?
  "Is `scope-id` an absolute-path scope whose directory does not exist?
   `dir?` answers whether a path is a directory (default: the filesystem).
   A non-path id is never gone."
  ([scope-id] (gone-dir? scope-id #(.isDirectory (java.io.File. ^String %))))
  ([scope-id dir?]
   (boolean (and (string? scope-id)
                 (str/starts-with? scope-id "/")
                 (not (dir? scope-id))))))

(defn plan
  "Scope ids + liveness port (+ optional `gone?` predicate) -> Plan.
   Worktree scope ids are judged by `liveness`. Any other id is :dead with
   :reason :gone-dir when `gone?` says its directory is gone, else counted
   under :ignored and never judged. Without `gone?` nothing is gone."
  ([scope-ids liveness] (plan scope-ids liveness (constantly false)))
  ([scope-ids liveness gone?]
   (reduce
    (fn [acc sid]
      (if-let [{:keys [parent-id branch]} (wt/parse-scope-id sid)]
        (let [v (branch-verdict liveness parent-id branch)
              v (if (#{:dead :live} v) v :unknown)]
          (update acc v conj {:scope-id sid :parent-id parent-id
                              :branch branch :verdict v}))
        (if (true? (gone? sid))
          (update acc :dead conj {:scope-id sid :parent-id sid :branch ""
                                  :verdict :dead :reason :gone-dir})
          (update acc :ignored inc))))
    {:dead [] :live [] :unknown [] :ignored 0}
    (sort (distinct scope-ids)))))

(defn summary
  "Plan -> counts, for logs and tool output. :idle only when the plan was
   judged for it; an idle scope is also counted under :live or :ignored. Pure."
  [p]
  (cond-> {:dead (count (:dead p)) :live (count (:live p))
           :unknown (count (:unknown p)) :ignored (:ignored p)}
    (:idle p) (assoc :idle (count (:idle p)))))

;; =============================================================================
;; Boundary
;; =============================================================================

(defn- default-purge-fn []
  (requiring-resolve 'hive-carto.cartography.purge/purge-scope!))

(defn candidate-ids
  "The candidate source's scope ids as a vector of strings, whatever
   collection the source answers with."
  [candidates]
  (into [] (filter string?) (candidate-scope-ids candidates)))

(defn- default-clear-state-fn []
  (requiring-resolve 'hive-carto.cartography.handlers.scan-state/clear-scan-state!))

(defn- default-archive-fn []
  (requiring-resolve 'hive-carto.cartography.worktree.archive/archive-scope!))

(defn- archive-then-purge
  "Copy `row`'s scope out with `archive`, and purge it with `purge` ONLY when
   the copy is an ok Result. After a purge, `clear` forgets the scope's
   scan-state row: candidates are read from scan-state, so a purged scope
   whose row survives comes back as :dead on every later pass. Never
   throws; answers one :purged report row."
  [archive purge clear {:keys [scope-id branch reason verdict]}]
  (let [copied (try (archive scope-id {:verdict verdict
                                       :reason  (or reason :branch-gone)
                                       :branch  branch})
                    (catch Throwable t
                      (r/err :snippet-gc/archive-failed
                             {:message (or (ex-message t) (str (class t)))})))]
    (if (or (not (map? copied)) (r/err? copied))
      {:scope-id scope-id
       :error    "archive failed; scope kept"
       :archive-error (if (map? copied) (:error copied) copied)}
      (let [file (get-in copied [:ok :file])]
        (try (let [result (purge scope-id :i-mean-it true)]
               {:scope-id scope-id :archive file :result result
                :cleared? (try (clear scope-id) true
                               (catch Throwable _ false))})
             (catch Throwable t
               {:scope-id scope-id :archive file
                :error (or (ex-message t) (str (class t)))}))))))

(defn- judge-idle
  "`p` with its :idle rows when `activity` and a positive `idle-ms` are given,
   else `p` as it is."
  [p scope-ids {:keys [activity idle-ms now-ms]}]
  (if (and activity idle-ms (pos? idle-ms))
    (assoc p :idle (idle/select (idle/candidates scope-ids p) activity
                                (or now-ms (System/currentTimeMillis)) idle-ms))
    p))

(defn- still-idle?
  "Is an :idle `row` idle now? A pass can run for minutes, and a scan or a
   commit in between brings the scope back into use. Any other row passes."
  [{:keys [activity idle-ms now-ms]} row]
  (or (not= :idle (:verdict row))
      (boolean (seq (idle/select [row] activity
                                 (or now-ms (System/currentTimeMillis)) idle-ms)))))

(defn- purge-targets!
  "`archive-then-purge` each plan row of `targets` through the ports in the
   `sweep!` opts; a vector of :purged rows. An idle row in use again is
   skipped."
  [targets {:keys [archive-fn purge-fn clear-state-fn] :as opts}]
  (let [archive (or archive-fn (default-archive-fn))
        purge   (or purge-fn (default-purge-fn))
        clear   (or clear-state-fn (default-clear-state-fn))]
    (into []
          (comp (filter #(still-idle? opts %))
                (map #(archive-then-purge archive purge clear %)))
          targets)))

(defn sweep!
  "Run one GC pass.

   opts:
     :candidates  ICandidateSource (required)
     :liveness    IBranchLiveness  (required)
     :gone-dir?   (fn [scope-id]) -> true when a path scope's directory is
                  gone, making it :dead; default: no path scope is judged
     :i-mean-it   true to purge; anything else is a dry run
     :max-scopes  purge at most this many scopes per pass (default 50), dead
                  ones before idle ones
     :activity    idle/IScopeActivity; with :idle-ms, the plan gets an :idle
                  row for every scope unused that long. Without either, no
                  scope is judged idle
     :idle-ms     how long a scope must have been unused to be :idle
     :evict-idle? true to purge the :idle rows too; anything else reports them
     :now-ms      the clock, for tests
     :archive-fn  (fn [scope-id extra]) -> hive-dsl Result {:file ...}; the
                  copy taken BEFORE a purge. Default
                  worktree.archive/archive-scope!. A failed copy keeps the
                  scope.
     :purge-fn    (fn [scope & {:keys [i-mean-it]}]); default purge-scope!
     :clear-state-fn (fn [scope-id]); run after a purge so the scope leaves
                  the candidate set. Default
                  handlers.scan-state/clear-scan-state!

   Returns {:dry-run? :summary :purged [...] :plan Plan}; each :purged row
   carries :archive (the file) and :cleared?, or :error. An idle scope that is
   in use again when its turn comes is skipped and has no :purged row."
  [{:keys [candidates liveness gone-dir? i-mean-it max-scopes evict-idle?]
    :or {max-scopes 50} :as opts}]
  (let [ids     (candidate-ids candidates)
        p       (-> (plan ids liveness (or gone-dir? (constantly false)))
                    (judge-idle ids opts))
        apply?  (true? i-mean-it)
        targets (take max-scopes (concat (:dead p) (when (true? evict-idle?) (:idle p))))
        purged  (if apply? (purge-targets! targets opts) [])]
    (log/info "carto/snippet-gc:" (if apply? "applied" "dry-run")
              (summary p) "purged" (count purged))
    {:dry-run? (not apply?)
     :summary  (summary p)
     :purged   purged
     :plan     p}))

;; =============================================================================
;; Adapters
;; =============================================================================

(defn- slot-query []
  (requiring-resolve 'hive-carto.cartography.slots/query))

(defrecord KgCandidateSource []
  ICandidateSource
  (candidate-scope-ids [_]
    (let [q (slot-query)]
      (into (set (map first (q :carto '[:find ?s
                                        :where
                                        [?e :kg-edge/scope ?s]
                                        [?e :kg-edge/created-by "cartography"]])))
            (map first)
            (q :carto '[:find ?pid :where [_ :carto.scan-state/project-id ?pid]])))))

(defrecord UnionCandidateSource [sources]
  ICandidateSource
  (candidate-scope-ids [_]
    ;; One source failing (the vector store unreachable) must not blind the
    ;; pass to the others: its ids are skipped and the failure logged.
    (into #{}
          (mapcat (fn [src]
                    (try (candidate-ids src)
                         (catch Throwable t
                           (log/warn "carto/snippet-gc: candidate source failed:"
                                     (.getSimpleName (class src)) (ex-message t))
                           []))))
          sources)))

(defn held-values
  "Facet hits [{:value :count}] -> the string values that still hold points.
   Qdrant goes on listing a value after its last point is deleted, with
   :count 0. Such a scope has nothing to purge, and as a candidate it came
   back :dead on every pass. A hit without a :count is kept. Pure."
  [hits]
  (into [] (comp (remove #(= 0 (:count %))) (keep :value) (filter string?)) hits))

(defn facet-values
  "Pure: a parsed qdrant `/facet` response -> the `held-values` of its hits."
  [body]
  (held-values (get-in body [:result :hits])))

(defn- json-post!
  "Boundary: POST `body` as JSON to `url`; the parsed response, keyword keys.
   clojure.data.json is soft-resolved: carto does not declare it."
  [url body]
  (let [write  (requiring-resolve 'clojure.data.json/write-str)
        read   (requiring-resolve 'clojure.data.json/read-str)
        req    (-> (java.net.http.HttpRequest/newBuilder (java.net.URI. ^String url))
                   (.header "content-type" "application/json")
                   (.timeout (java.time.Duration/ofSeconds 120))
                   (.POST (java.net.http.HttpRequest$BodyPublishers/ofString ^String (write body)))
                   (.build))
        resp   (.send (java.net.http.HttpClient/newHttpClient) req
                      (java.net.http.HttpResponse$BodyHandlers/ofString))]
    (when-not (= 200 (.statusCode resp))
      (throw (ex-info "qdrant facet request failed" {:status (.statusCode resp) :url url})))
    (read (.body resp) :key-fn keyword)))

(defn- facade-capable?
  "Boundary: does the :carto store answer `vectordb-facade/distinct-values`?
   False when the facade cannot be loaded."
  []
  (boolean (some-> (try (requiring-resolve
                         'hive-carto.cartography.vectordb-facade/distinct-values-capable?)
                        (catch Throwable _ nil))
                   (apply []))))

(defn- facade-distinct!
  "Boundary: `vectordb-facade/distinct-values` of FIELD with OPTS."
  [field opts]
  (apply (requiring-resolve 'hive-carto.cartography.vectordb-facade/distinct-values)
         field (mapcat identity opts)))

(defrecord QdrantFacetCandidateSource [url collection limit post! capable? distinct!]
  ICandidateSource
  (candidate-scope-ids [_]
    (if (capable?)
      (held-values (distinct! "project-id" {:limit limit}))
      (facet-values (post! (str url "/collections/" collection "/facet")
                           {:key "project-id" :limit limit :exact true})))))

(defn qdrant-facet-source
  "Every project-id the vector store itself holds carto points under.
   KgCandidateSource only knows scopes the KG or scan-state still remember;
   on 2026-11-18 81% of carto points carried ids neither did, so a GC fed
   only by it could never see them.

   Read through `vectordb-facade/distinct-values` when the :carto store has
   the :distinct-values capability: the store's own gRPC client, deadline,
   breaker and api-key, and an exact answer or a throw, never a cut list.
   Only without it, qdrant's REST `/facet` at :url is the fallback; that
   facet has no paging and cuts silently at `limit`.

   opts: :limit (default 100000)
         fallback only: :url (default http://localhost:6333, qdrant's REST
         port), :collection (default carto-snippets), :post! (fn [url body])
         -> parsed response
         for tests: :capable? (fn []) and :distinct! (fn [field opts])"
  ([] (qdrant-facet-source {}))
  ([{:keys [url collection limit post! capable? distinct!]}]
   (->QdrantFacetCandidateSource (or url "http://localhost:6333")
                                 (or collection "carto-snippets")
                                 (or limit 100000)
                                 (or post! json-post!)
                                 (or capable? facade-capable?)
                                 (or distinct! facade-distinct!))))

(defrecord GitBranchLiveness [checkouts-of branches-of]
  IBranchLiveness
  (branch-verdict [_ parent-id branch]
    (let [readings (into [] (comp (map branches-of) (remove #{:not-a-checkout}))
                         (checkouts-of parent-id))]
      (cond (empty? readings)                     :unknown
            (some #(contains? % branch) readings) :live
            (some nil? readings)                  :unknown
            :else                                 :dead))))

(defn- scan-state-snapshot
  "Every scan-state row carto remembers, persisted and live, as
   {scope-id state}. {} when neither can be read."
  []
  (let [read-all (requiring-resolve 'hive-carto.cartography.handlers.scan-state-store/read-scan-states)
        live     @(requiring-resolve 'hive-carto.cartography.handlers.scan-state/scan-state)
        q        (slot-query)]
    (merge (try (read-all (fn [query] (q :carto query))) (catch Throwable _ {}))
           (try @live (catch Throwable _ {})))))

(defn default-ports
  "{:liveness IBranchLiveness :activity idle/IScopeActivity} over the
   checkouts `checkouts/checkout-locator` finds. Build one per pass: lookups
   and worktree listings are memoized for its lifetime and shared by both.
   File times and this process's scan-state are read at every call.

   opts (for tests): :manifest-paths, :resolve-dir (parent-id -> dir),
   :scan-states ({scope-id state}), :direct-project-id, :branches-of."
  ([] (default-ports {}))
  ([{:keys [scan-states branches-of] :as opts}]
   (let [states    (delay (or scan-states (scan-state-snapshot)))
         locate    (checkouts/checkout-locator opts states)
         worktrees (memoize checkouts/checkout-worktrees)]
     {:liveness (->GitBranchLiveness
                 locate (memoize (or branches-of (comp checkouts/labels-of worktrees))))
      :activity (idle/->ScopeActivity (checkouts/scope-dirs locate worktrees)
                                      idle/checkout-active-ms
                                      (idle/scan-reader states))})))

(defn default-liveness
  "The :liveness of `default-ports`; same opts."
  ([] (default-liveness {}))
  ([opts] (:liveness (default-ports opts))))

(m/=> plan [:function
            [:=> [:cat [:sequential :string] :any] Plan]
            [:=> [:cat [:sequential :string] :any ifn?] Plan]])
(m/=> gone-dir? [:function
                 [:=> [:cat :any] :boolean]
                 [:=> [:cat :any ifn?] :boolean]])
(m/=> summary [:=> [:cat Plan] [:map-of :keyword :int]])
(m/=> held-values [:=> [:cat [:sequential :map]] [:vector :string]])
(m/=> facet-values [:=> [:cat :any] [:vector :string]])
