;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.polyglot.leg
  "`carto auto`'s polyglot leg: a plan/execute pair, not a pyramid.

   THE SHAPE
   ---------
   Four gates stand between `auto` and the engine, and any of them can end
   the leg:

     1. routing   did the caller turn this tier off?
     2. target    does the scope name a directory that actually exists?
     3. baseline  does the tier's own staleness warrant a scan?
     4. engine    is the analyzer installed on this host?

   Nested, they compound into one expression whose failure branches cannot be
   read side by side. Here they are a VECTOR OF STAGES over a single context
   value: each stage answers exactly one question and either stamps a terminal
   `:action` or passes the context on enriched. A fifth gate is a vector
   entry, not another level of indentation.

   ORDER IS THE CONTRACT, not an implementation detail. Each gate is strictly
   more expensive than the one before it — a keyword compare, a stat, a store
   read plus filesystem walk, a process spawn — so the cheap answer always
   short-circuits the expensive question. The common pure-Clojure scope never
   reaches gate 4.

   STRATIFICATION
   --------------
     `plan`     Collect + Promote. Resolves, classifies, probes, DECIDES.
                Reads the world; writes nothing. Safe to call to find out what
                `auto` would do.
     `execute!` Boundary. A multimethod on the planned `:action`; only the
                `:index` method has an effect, the rest project data.

   The action set is closed, so this could be a `case`. It is a multimethod
   because a second provider tier adds a method instead of editing a branch,
   and because `handlers.auto` already dispatches its Clojure leg this way —
   one shape for both legs of one command."
  ;; `run!` here is the leg's own verb — plan then execute. Shadowing
  ;; clojure.core/run! is deliberate: this ns never iterates for side effects.
  (:refer-clojure :exclude [run!])
  (:require [hive-carto.cartography.baseline.polyglot :as pg]
            [hive-carto.cartography.config :as carto-config]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.ports :as ports]
            [malli.core :as m]
            [clojure.string :as str]
            [hive-carto.cartography.lang.tier :as tier]
            [hive-carto.cartography.worktree :as wt]
            [hive-carto.cartography.scan.polyglot.tier-analyzer :as tier-analyzer]
            [hive-carto.cartography.lang.ports :as lang]
            [hive-carto.cartography.scan.polyglot.cbm-session :as cbm-session]
            [hive-carto.cartography.scan.polyglot.cbm-pool :as cbm-pool]))

;; =============================================================================
;; Domain
;; =============================================================================

(def routings
  "How the caller wants the tier routed. Closed set.

     :auto   index when the tier is cold or stale, skip otherwise
     :force  index whatever the baseline says
     :off    never index, and never even classify"
  #{:auto :force :off})

(def actions
  "What `plan` decided to do. Closed set; one `execute!` method each."
  #{:off :unresolvable :skipped :unavailable :index})

(def warrants-scan
  "Baseline strategies that justify calling the engine."
  #{:cold :warm-stale})

(defrecord LegContext
  [routing depth binary scope project-id project-dir worktree only-files
   descriptor analyzer analyzers tiers action])

(defn ->routing
  "Coerce a caller's `:polyglot` value to a member of `routings`.

   Accepts keyword, string and boolean spellings, because this value arrives
   over MCP — where JSON gives strings and booleans — and from in-process
   Clojure callers alike. Anything unrecognised reads as :auto: a typo must
   not silently disable a tier."
  [v]
  (cond
    (or (false? v) (= v "off")   (= v :off)   (= v "false")) :off
    (or (true? v)  (= v "force") (= v :force) (= v "true"))  :force
    :else :auto))

(defn- directory?
  "True when `path` names an existing directory on this host."
  [path]
  (boolean (and (string? path) (.isDirectory (java.io.File. ^String path)))))

;; =============================================================================
;; Stages — each answers ONE gate. A stamped :action ends the plan.
;; =============================================================================

(defn- stage-routing
  "Gate 1. An :off tier is neither classified nor probed."
  [ctx]
  (cond-> ctx
    (= :off (:routing ctx)) (assoc :action :off)))

(defn- stage-target
  "Gate 2. Resolve the scope AGAINST DISK.

   A blank scope is REFUSED, not resolved: `resolve-scan-scope` falls back to
   the server's working directory, which would index whichever project the
   server happens to run in. This tier writes to the index, so the scope is
   required and never inferred.

   `resolve-scan-scope` answers for any string by synthesizing a path under
   the projects root, so a typo yields a well-formed descriptor pointing at
   nothing. Without this probe the engine would be spawned against it."
  [ctx]
  (if (str/blank? (:scope ctx))
    (assoc ctx :action :unresolvable)
    (let [{:keys [project-id project-dir worktree]} (carto-config/resolve-scan-scope (:scope ctx))]
      (if (directory? project-dir)
        (assoc ctx :project-id project-id :project-dir project-dir :worktree worktree)
        (assoc ctx :action :unresolvable)))))

(defn- stage-delta
  "Gate 2b. What this scope may index AT ALL.

   A caller's own `:only-files` (a write re-indexing the one file it touched)
   is kept as given. Otherwise a WORKTREE scope indexes its delta over the
   parent checkout, read once here through `worktree/git-delta`:

     delta known, non-empty   `:only-files` is the delta; every later gate
                              and the store write see only those files
     delta known, empty       index the entire worktree under its OWN key;
                              the parent's index does not populate this scope
     delta unknown            git could not answer, so the whole worktree
                              is indexed under its OWN key (never the
                              parent's) and `:worktree-delta :unavailable`
                              rides on the context for the report

   A scope that is not a worktree passes through untouched."
  [ctx]
  (let [{:keys [worktree only-files]} ctx]
    (cond
      (some? only-files) (update ctx :only-files set)
      (nil? worktree)    ctx
      :else
      (let [{:keys [main-dir worktree-dir]} worktree
            delta (wt/git-delta main-dir worktree-dir)]
        (cond
          (nil? delta)
          (assoc ctx :worktree-delta :unavailable)

          :else
          (let [files (wt/delta-paths worktree-dir delta
                                      #(.isFile (java.io.File. ^String %)))]
            (if (empty? files)
              (assoc ctx :worktree-delta :empty)
              (assoc ctx :only-files files))))))))

(defn- stage-baseline
  "Gate 3. The tier's own staleness, from its own hash namespace.
   `:force` asserts :cold rather than asking. `:only-files` restricts the
   walk, so a worktree's untouched files never read as added."
  [ctx]
  (let [descriptor (pg/classify-scope {:scope      (:project-id ctx)
                                       :scope-dir  (:project-dir ctx)
                                       :only-files (:only-files ctx)})
        strategy   (if (= :force (:routing ctx)) :cold (:strategy descriptor))
        ctx        (assoc ctx :descriptor (assoc descriptor :strategy strategy))]
    (cond-> ctx
      (not (contains? warrants-scan strategy)) (assoc :action :skipped))))

(defn- present-extensions
  "The foreign extensions that occur under `project-dir`: one walk,
   git-ignore aware, keeping an extension in the bootstrap probe set or one
   some tier in `tiers` claims, restricted to `only-files` when given so a
   tier whose language the delta does not touch is never probed.
   Empty when the walk cannot run. A tier whose `claims-extension?` throws
   claims nothing."
  [project-dir only-files tiers]
  (let [claimed? (fn [ext]
                   (some #(try (lang/claims-extension? % ext)
                               (catch Throwable _tier-claims-nothing false))
                         tiers))
        keep?    (fn [ext] (or (contains? pg/bootstrap-exts ext) (claimed? ext)))]
    (into #{}
          (keep pg/path-ext)
          (wt/select-only project-dir only-files
                          (or (pg/walk-exts project-dir keep?) #{})))))

(defn- make-engine
  "The generic engine for `ctx`, driven by `:engine-transport`: `:session`
   (default) takes a held stdio session from `cbm-pool`, `:cli` spawns per
   call. The session is taken lazily, so an engine that is planned but never
   called spawns nothing beyond the availability probe."
  [ctx claimed]
  (let [opts (cond-> {}
               (:binary ctx) (assoc :binary (:binary ctx))
               (seq claimed) (assoc :exclude-exts claimed))]
    (if (= :cli (:engine-transport ctx))
      (cbm/make-analyzer opts)
      (cbm-pool/make-pooled-analyzer opts))))

(defn- stage-engine
  "Gate 4. Probed LAST, and only once a scan is warranted, so a scope with no
   foreign source costs a filesystem walk and no process spawn.

   Two kinds of analyzer, in this order:

     native   a language TIER that indexes its own language
              (`lang.ports/ILangIndex`), one per tier whose extensions occur
              under the scope. It answers with the compiler's own binding:
              packages, receivers, structural satisfaction.
     engine   the generic tree-sitter engine, told to leave every extension a
              native tier claimed alone, so one declaration never lands twice.

   Either alone is enough to index; neither is `:unavailable`.

   The engine joins only when some present extension is one no native tier
   claimed, or when nothing was classified at all. Otherwise it would re-read
   the whole module to store nothing: measured 2026-09-24, a one-file Zig
   reindex spent 24 ms in the Zig tier and 61 s in the engine, which then
   reported 0 files; measured 2026-10-04, a bash-only scope spent ~40 s in the
   engine and failed the scan `:polyglot/nodes-empty` after the bash tier had
   indexed it.

   `:tiers` is the seam for native routing: given, exactly those tiers are
   considered. An injected `:analyzer` stands in for the ENGINE and is the
   whole analyzer set unless `:tiers` says otherwise, so a test that injects
   one is never joined by whatever tier library happens to be on the
   classpath."
  [ctx]
  (let [tiers     (cond
                    (some? (:tiers ctx)) (:tiers ctx)
                    (:analyzer ctx)      []
                    :else                (tier/all-tiers))
        present   (present-extensions (:project-dir ctx) (:only-files ctx) tiers)
        native    (tier-analyzer/analyzers-for tiers present)
        claimed   (tier-analyzer/claimed-extensions native present)
        engine    (or (:analyzer ctx) (make-engine ctx claimed))
        engine?   (or (empty? present)
                      (seq (remove (set claimed) present)))
        analyzers (cond-> native
                    (and engine? (ports/-available? engine)) (conj engine))]
    (assoc ctx
           :analyzer  engine
           :analyzers analyzers
           :present   present
           :action    (if (seq analyzers) :index :unavailable))))

(def ^:private stages
  "Cheapest gate first. See ORDER IS THE CONTRACT above."
  [stage-routing stage-target stage-delta stage-baseline stage-engine])

;; =============================================================================
;; Plan (Collect + Promote) — decides, never writes
;; =============================================================================

(defn plan
  "LegRequest -> LegContext carrying a terminal `:action`.

   Request keys: :scope, :routing, :depth (engine index depth), :binary,
   :analyzer (the test injection point). Reads the world; writes nothing, so
   it is also the honest answer to `what would auto do here`."
  [request]
  (reduce (fn [ctx stage]
            (let [ctx (stage ctx)]
              (if (:action ctx) (reduced ctx) ctx)))
          (map->LegContext request)
          stages))

;; =============================================================================
;; Execute (Boundary) — one method per action
;; =============================================================================

(defmulti execute!
  "Planned LegContext -> the report map `auto` merges under :polyglot.
   Dispatches on the action `plan` stamped."
  :action)

(defmethod execute! :off
  [_ctx]
  {:strategy :off})

(defmethod execute! :unresolvable
  [{:keys [scope]}]
  {:strategy :none :reason :unresolvable-scope :scope scope})

(defmethod execute! :skipped
  [{:keys [descriptor]}]
  (assoc descriptor :indexed? false))

(defmethod execute! :unavailable
  [{:keys [descriptor binary]}]
  (assoc descriptor
         :indexed? false
         :reason   :analyzer-unavailable
         :message  (str "polyglot tier skipped: analyzer unavailable ("
                        (or binary cbm/default-binary)
                        ") and no language tier indexes this scope — install the"
                        " engine or pass :binary, or put a tier library such as"
                        " hive-shape-go on the classpath")))

(defmethod execute! :index
  [{:keys [descriptor project-id project-dir analyzer analyzers depth
           only-files worktree worktree-delta present]}]
  (let [report (try
                 (index/scan-polyglot! {:project-id  project-id
                                        :project-dir project-dir
                                        :analyzer    analyzer
                                        :analyzers   analyzers
                                        :opts        (cond-> {:mode (or depth "fast")}
                                                       (some? only-files)
                                                       (assoc :only-files only-files))})
                 (finally
                   (doseq [a (distinct (cons analyzer analyzers))]
                     (cbm-session/release! a))))]
    (cond-> (assoc descriptor
                   :indexed? true
                   :report   (cond-> report
                               (seq present) (assoc :source-exts (vec (sort present)))))
      (some? only-files) (assoc :only-files (count only-files))
      worktree           (assoc :worktree (cond-> (select-keys worktree [:parent-id :branch :worktree-dir])
                                            (some? only-files)  (assoc :strategy :delta)
                                            (nil? only-files)   (assoc :strategy :full)
                                            worktree-delta      (assoc :reason worktree-delta))))))

(defmethod execute! :default
  [{:keys [action]}]
  {:strategy :none :reason :unplanned-action :action action})

(defn run!
  "Plan the leg, then execute the plan. The two halves stay callable apart:
   `plan` is what tests and a future `auto --dry-run` ask."
  [request]
  (execute! (plan request)))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def Routing (into [:enum] routings))
(def Action (into [:enum] actions))

(def LegRequest
  "What the handler hands the leg. `:analyzer` is the engine's injection seam
   and `:tiers` the native tiers'. `:engine-transport` picks how the engine is
   driven: `:session` (default) holds one stdio session for the whole scan,
   `:cli` spawns one subprocess per engine call."
  [:map
   [:scope      {:optional true} [:maybe :string]]
   [:routing    {:optional true} [:maybe Routing]]
   [:depth      {:optional true} [:maybe :string]]
   [:binary     {:optional true} [:maybe :string]]
   [:engine-transport {:optional true} [:maybe [:enum :session :cli]]]
   [:analyzer   {:optional true} [:maybe :any]]
   [:tiers      {:optional true} [:maybe [:sequential :any]]]
   ;; the files a write touched: the store write is restricted to them
   [:only-files {:optional true} [:maybe [:or [:set :string] [:sequential :string]]]]])

(def LegReport
  "What `auto` merges under :polyglot. `:strategy` is always present so a
   caller can branch on it without first asking which action ran."
  [:map
   [:strategy   :keyword]
   [:indexed?   {:optional true} :boolean]
   [:reason     {:optional true} :keyword]
   [:report     {:optional true} :map]
   [:only-files {:optional true} :int]
   [:worktree   {:optional true} :map]])

(m/=> ->routing [:=> [:cat :any] Routing])
(m/=> plan [:=> [:cat LegRequest] [:map [:action Action]]])
(m/=> run! [:=> [:cat LegRequest] LegReport])

(m/=> execute! [:=> [:cat [:map [:action {:optional true} [:maybe :keyword]]]] LegReport])
