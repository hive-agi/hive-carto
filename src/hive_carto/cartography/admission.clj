;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.admission
  "Admission control for carto commands: how many calls of each kind may run
   at once in the shared JVM, how many may wait, and what a caller hears when
   neither is possible.

   Before this namespace, nothing bounded carto work. Each call took a fresh
   thread for its timeout wrapper and often another for its query budget;
   a timed-out call was `future-cancel`ed, which cannot stop a CPU loop or a
   blocked gRPC read, so its work kept running while the agent retried and
   started another copy. Under hundreds of agents that is how the JVM ends
   in GC thrash with nobody told why.

   LANES. Every command maps to one lane (`lane-of`). A lane is a fair
   semaphore plus a cap on waiters:

     :read   interactive lookups (definition, callers, read-form, search)
     :heavy  whole-scope analysis (structural-grep, impact, detectors,
             verify ladders, live refs, run-tests)
     :edit   file mutations and refactor transactions
     :index  scan / sync / auto

   Control commands (status, cancel, help, describe, multi) are never
   admitted: `multi` because each of its ops is admitted on its own, the rest
   because they must answer precisely when everything else is saturated.

   THE CONTRACT.
     - A call is admitted or rejected BEFORE any work or thread starts.
     - Rejection is immediate when the lane's wait queue is full, and after
       the lane's wait budget otherwise. Either way the caller gets a reason,
       the lane's load, and a retry hint, never a silent hang.
     - A permit is released when the work actually ENDS, not when the caller
       stops waiting. A timed-out call that is still burning CPU keeps its
       permit, so the lane reports the load that really exists and new calls
       are turned away instead of stacking on top of it.
     - Timed-out work is asked to stop through a cancel token that long loops
       poll with `check-cancelled!`.
     - Re-entrant: a handler that dispatches another carto command on the same
       call does not take a second permit, so a lane can never deadlock on
       itself.

   Sizes default to `default-lanes` and are overridable per lane from the
   environment (HIVE_CARTO_LANE_<LANE>_PERMITS / _MAX_WAITING / _WAIT_MS) or
   programmatically with `configure!`."
  (:require [clojure.string :as str]
            [hive-spi.log.ports :as log]
            [malli.core :as m])
  (:import [java.util.concurrent Semaphore TimeUnit]
           [java.util.concurrent.atomic AtomicBoolean]))

;; =============================================================================
;; Lane configuration
;; =============================================================================

(def default-lanes
  "Per-lane {:permits running-at-once :max-waiting queued-at-once :wait-ms
   longest a caller queues}. Sized for one shared JVM: reads are cheap after
   the staleness and schema levers, heavy analysis is not."
  {:read  {:permits 32 :max-waiting 256 :wait-ms 10000}
   ;; :per-scope-max keeps one scope's parallel analysis (a ling sweeping its
   ;; repo) from holding every permit: with 4/4 held by one scope, detectors on
   ;; other scopes starved until their wait budget ran out. nil = no cap.
   :heavy {:permits 4  :max-waiting 16  :wait-ms 30000 :per-scope-max 3}
   :edit  {:permits 8  :max-waiting 64  :wait-ms 30000}
   :index {:permits 2  :max-waiting 8   :wait-ms 5000}})

(def ^:private control-commands
  "Never admitted: they must answer when every lane is full, or they only
   fan out to commands that are admitted themselves."
  #{"help" "describe" "multi" "status" "cancel" "carto-editing-status"
    "carto_detect_list" "recipe-list" "patterns-list" "action_head" "action_log"
    "guard-status" "guard-release"})

(def ^:private index-lane
  #{"scan" "sync" "auto" "scan-polyglot" "reset-scope"})

(def ^:private edit-lane
  #{"write-form" "insert-form" "delete-form" "create-file" "delete-file"
    "edn-edit" "ensure-require" "ns-edit" "carto_transform" "raw-splice"
    "carto_move_forms" "carto_update_callers_requires" "move-namespace"
    "extract-namespace" "extract-helper" "rename-symbol" "prune-requires" "tidy"
    "recipe" "formula" "refactor-tx" "rewrite" "kg-rewrite-paths"
    "action_commit" "action_undo" "action_redo_to" "action_checkout"
    "action_redo_branches" "scaffold-test"})

(def ^:private heavy-lane
  #{"structural-grep" "structural-search" "semantic-grep" "impact" "understand"
    "carto_detect" "carto_coverage" "contract-density" "carto_verify_isomorphism"
    "carto_verify_emit-types" "mallify" "run-tests" "patterns-run"
    "suggest-extraction" "speculate-branches" "candidate-preview"
    "relocate-plan" "carto_cut_edges" "types" "ask" "action_plan" "stale"
    "ns-dag" "refactor-queue"
    "try-finally-scan"
    "mutants"})

(defn- live-refs?
  "`carto_refs` reads the index by default; the live source analysis it can be
   asked for is whole-scope work."
  [params]
  (contains? #{"live" "both"} (some-> (:source params) name str/lower-case)))

(defn lane-of
  "The lane `canonical` runs in for `params`, or nil for a control command
   that is never admitted. Pure."
  [canonical params]
  (cond
    (nil? canonical)                                    nil
    (contains? control-commands canonical)              nil
    (contains? index-lane canonical)                    :index
    (contains? edit-lane canonical)                     :edit
    (contains? heavy-lane canonical)                    :heavy
    (and (= "carto_refs" canonical) (live-refs? params)) :heavy
    :else                                               :read))

(defn- env-long
  [lane k]
  (let [var-name (str "HIVE_CARTO_LANE_" (str/upper-case (name lane)) "_"
                      (str/upper-case (str/replace (name k) "-" "_")))]
    (some-> (System/getenv var-name) str/trim parse-long)))

(defn- resolve-config
  "`default-lanes` merged with `overrides` ({lane {k v}}), then environment."
  [overrides]
  (into {}
        (map (fn [[lane cfg]]
               [lane (reduce (fn [c k]
                               (if-let [v (env-long lane k)] (assoc c k v) c))
                             (merge cfg (get overrides lane))
                             [:permits :max-waiting :wait-ms :per-scope-max])]))
        default-lanes))

(defn- make-lane
  "A lane: its semaphore, waiter count, counters, and the calls holding its
   permits (`:occupants`, id -> {:command :scope :caller :started-at
   :timed-out-at}), each entry present exactly while its permit is held."
  [cfg]
  {:cfg       cfg
   :semaphore (Semaphore. (int (:permits cfg)) true)
   :waiting   (atom 0)
   :occupants (atom {})
   :queue     (atom {})
   :stats     (atom {:admitted 0 :rejected-full 0 :rejected-wait 0 :timed-out 0})})

(defonce ^:private lanes (atom nil))

(defn configure!
  "Rebuild every lane from `default-lanes`, `overrides` and the environment.
   Calls already admitted keep the permits of the lanes they were admitted
   to. Returns the resolved config."
  ([] (configure! nil))
  ([overrides]
   (let [config (resolve-config overrides)]
     (reset! lanes (into {} (map (fn [[k cfg]] [k (make-lane cfg)])) config))
     config)))

(def ^:private lane-keys
  "Every key a lane built by the current `make-lane` carries."
  (set (keys (make-lane {:permits 1 :max-waiting 0 :wait-ms 0}))))

(defn- current-shape?
  "True when `l` carries a non-nil value under every key of `lane-keys`."
  [l]
  (and (map? l) (every? #(some? (get l %)) lane-keys)))

(defn migrate-lane
  "`l` brought to the current `make-lane` shape: every key it lacks (or holds
   nil under) is filled from a fresh lane built for its own :cfg, or `cfg`
   when it has none; every key it has is kept as it is, so its semaphore,
   waiter count, counters and occupants stay the live ones and calls
   admitted before the migration release into the same semaphore. A nil `l`
   is a fresh lane for `cfg`."
  [l cfg]
  (let [fresh (make-lane (or (:cfg l) cfg))]
    (if (map? l)
      (merge fresh (into {} (remove (comp nil? val)) l))
      fresh)))

(defn revalidate!
  "Migrate every stored lane whose shape the current `make-lane` no longer
   produces (see `migrate-lane`), in place, and log once which lanes were
   migrated and which keys each gained. Lanes not yet built stay unbuilt.
   Safe to call on every mount. Returns the lanes map now stored (nil when
   none was built)."
  []
  (let [config (resolve-config nil)
        [before after]
        (swap-vals! lanes
                    (fn [ls]
                      (when ls
                        (reduce (fn [acc k]
                                  (let [l (get acc k)]
                                    (if (current-shape? l)
                                      acc
                                      (assoc acc k (migrate-lane l (get config k))))))
                                ls
                                (keys default-lanes)))))
        migrated (into (sorted-map)
                       (keep (fn [[k l]]
                               (let [old (get before k)]
                                 (when-not (identical? l old)
                                   [k (vec (sort (remove #(some? (get old %)) lane-keys)))]))))
                       after)]
    (when (seq migrated)
      (log/warn "carto admission: migrated lanes built by older code to the current shape"
                {:added-keys migrated}))
    after))

(defn- lane
  "Lane `k`, building every lane on first use. The build is locked so two
   first callers cannot each create semaphores and split the accounting.
   A stored lane missing a key the current `make-lane` produces is migrated
   in place through `revalidate!` before it is handed out."
  [k]
  (let [ls (or @lanes
               (locking lanes
                 (or @lanes (do (configure!) @lanes))))
        l  (get ls k)]
    (if (or (current-shape? l) (not (contains? default-lanes k)))
      l
      (get (revalidate!) k))))

;; =============================================================================
;; Admission
;; =============================================================================

(def ^:dynamic *admitted*
  "The lane the current call was admitted to, or nil. Bound for the duration
   of admitted work so a nested dispatch does not take a second permit."
  nil)

(defn occupant-view
  "Pure. One occupant record at wall clock `now-ms` -> {:command :scope
   :caller :started-at (ISO-8601) :running-ms :timed-out?
   :timed-out-ms-ago}; absent :scope/:caller are omitted, :timed-out-ms-ago
   is present only for a timed-out occupant."
  [{:keys [command scope caller started-at timed-out-at]} now-ms]
  (cond-> {:command    command
           :started-at (str (java.time.Instant/ofEpochMilli (long started-at)))
           :running-ms (max 0 (- (long now-ms) (long started-at)))
           :timed-out? (some? timed-out-at)}
    scope        (assoc :scope scope)
    caller       (assoc :caller caller)
    timed-out-at (assoc :timed-out-ms-ago (max 0 (- (long now-ms) (long timed-out-at))))))

(defn- occupants-of
  "The lane's occupants as views, oldest first."
  [l now-ms]
  (->> (vals @(:occupants l))
       (sort-by :started-at)
       (mapv #(occupant-view % now-ms))))

(defn queued-view
  "Pure. One queued (not yet admitted) call at wall clock `now-ms` ->
   {:command :scope :caller :waiting-ms}; absent :scope/:caller are omitted."
  [{:keys [command scope caller queued-at]} now-ms]
  (cond-> {:command    command
           :waiting-ms (max 0 (- (long now-ms) (long queued-at)))}
    scope  (assoc :scope scope)
    caller (assoc :caller caller)))

(m/=> queued-view [:=> [:cat [:map [:command {:optional true} :any] [:scope {:optional true} :any] [:caller {:optional true} :any] [:queued-at int?]] int?] [:map [:waiting-ms int?]]])

(defn- queued-of
  "The lane's queued calls as views, longest-waiting first."
  [l now-ms]
  (->> (vals @(:queue l))
       (sort-by :queued-at)
       (mapv #(queued-view % now-ms))))

(defn scope-holds
  "Pure. How many of `occupants` (raw occupant records) run on `scope`."
  [occupants scope]
  (count (filter #(= scope (:scope %)) occupants)))

(m/=> scope-holds [:=> [:cat [:maybe [:sequential map?]] :any] nat-int?])

(defn scope-capped?
  "Pure. True when `cfg` caps permits per scope and `scope` already holds that
   many of the `occupants`. A call without a scope is never capped."
  [cfg occupants scope]
  (boolean
   (when-let [cap (:per-scope-max cfg)]
     (and scope (>= (long (scope-holds occupants scope)) (long cap))))))

(m/=> scope-capped? [:=> [:cat [:maybe map?] [:maybe [:sequential map?]] :any] :boolean])

(defn- load-of
  [{:keys [cfg semaphore waiting] :as l}]
  (let [now (System/currentTimeMillis)]
    {:permits   (:permits cfg)
     :running   (- (long (:permits cfg)) (.availablePermits ^Semaphore semaphore))
     :waiting   @waiting
     :queued    (queued-of l now)
     :occupants (occupants-of l now)}))

(defn- await-permit!
  "Wait up to the lane's wait budget for a permit while `capped?` is false.
   A call whose scope already holds the lane's `:per-scope-max` permits does
   not take one even when it is free: it polls until its scope drops under the
   cap, so the free permit goes to another scope's call. The cap is soft (two
   same-scope calls can pass the check together) which is enough to stop one
   scope holding every permit."
  [^Semaphore semaphore cfg capped?]
  (let [deadline (+ (System/currentTimeMillis) (long (:wait-ms cfg)))]
    (try
      (loop []
        (let [remaining (- deadline (System/currentTimeMillis))]
          (cond
            (<= remaining 0) false
            (capped?)        (do (Thread/sleep (long (min 25 remaining))) (recur))
            :else            (or (.tryAcquire semaphore (long (min 50 remaining)) TimeUnit/MILLISECONDS)
                                 (recur)))))
      (catch InterruptedException _ false))))

(defn admit!
  "Try to admit a call to lane `k`. `occupant` ({:command :scope :caller
   :started-at}, all optional) describes the call; while admitted it is listed
   in the lane's occupants, which a refusal and `snapshot` report. While it
   waits it is listed in the lane's `:queued` view.

   A lane with `:per-scope-max` never lets one `:scope` hold more than that
   many permits at once: further calls of that scope wait (or are rejected
   like any other waiter) while other scopes' calls take the free permits.

   -> {:release (fn [] ...) :occupant-id id}
                               admitted; call :release exactly when the work
                               ends (idempotent, safe to call twice); the
                               occupant leaves the list on release
      {:rejected reason ...}    not admitted; reason is :queue-full or
                               :wait-timeout, with the lane's load, its
                               :occupants, its :queued calls and a
                               :retry-after-ms hint
      {:release (fn [] nil)}    no lane (control command) or already admitted"
  ([k] (admit! k nil))
  ([k occupant]
   (let [l (when (and k (nil? *admitted*)) (lane k))]
     (if-not l
       {:release (fn [] nil) :lane *admitted*}
       (let [{:keys [cfg ^Semaphore semaphore waiting stats occupants queue]} l
             released (AtomicBoolean. false)
             occ-id   (str (java.util.UUID/randomUUID))
             scope    (:scope occupant)
             capped?  #(scope-capped? cfg (vals @occupants) scope)
             release  (fn []
                        (when (.compareAndSet released false true)
                          (swap! occupants dissoc occ-id)
                          (.release semaphore)))
             granted  (fn []
                        (swap! stats update :admitted inc)
                        (swap! occupants assoc occ-id
                               (-> (select-keys occupant [:command :scope :caller :started-at])
                                   (update :started-at #(or % (System/currentTimeMillis)))))
                        {:release release :lane k :occupant-id occ-id})]
         (cond
           (and (not (capped?)) (.tryAcquire semaphore))
           (granted)

           (>= (long @waiting) (long (:max-waiting cfg)))
           (do (swap! stats update :rejected-full inc)
               (merge {:rejected :queue-full :lane k
                       :retry-after-ms (min 5000 (max 500 (quot (long (:wait-ms cfg)) 4)))}
                      (load-of l)))

           :else
           (let [_  (swap! waiting inc)
                 _  (swap! queue assoc occ-id
                           (-> (select-keys occupant [:command :scope :caller])
                               (assoc :queued-at (System/currentTimeMillis))))
                 ok (try
                      (await-permit! semaphore cfg capped?)
                      (finally (swap! waiting dec)
                               (swap! queue dissoc occ-id)))]
             (if ok
               (granted)
               (do (swap! stats update :rejected-wait inc)
                   (merge {:rejected :wait-timeout :lane k
                           :waited-ms (:wait-ms cfg)
                           :retry-after-ms (:wait-ms cfg)}
                          (when (capped?) {:scope-capped scope})
                          (load-of l)))))))))))

(defn record-timeout!
  "Count a call in lane `k` that outran its caller's budget and, given the
   `occupant-id` its admission returned, stamp that occupant `:timed-out-at`
   so it stays visible as timed-out work until its permit is released."
  ([k] (record-timeout! k nil))
  ([k occupant-id]
   (when-let [l (and k (lane k))]
     (swap! (:stats l) update :timed-out inc)
     (when occupant-id
       (swap! (:occupants l)
              (fn [occ]
                (if (contains? occ occupant-id)
                  (assoc-in occ [occupant-id :timed-out-at] (System/currentTimeMillis))
                  occ)))))
   nil))

(defn- describe-occupant
  "One occupant view as a clause of the refusal text."
  [{:keys [command scope caller started-at running-ms timed-out? timed-out-ms-ago]}]
  (str command
       (when scope (str " on " scope))
       (when caller (str " by " caller))
       " since " started-at " (" (quot (long running-ms) 1000) " s"
       (when timed-out?
         (str ", its caller timed out " (quot (long (or timed-out-ms-ago 0)) 1000)
              " s ago and the work is still running"))
       ")"))

(defn- describe-queued
  "One queued-call view as a clause of the refusal text."
  [{:keys [command scope caller waiting-ms]}]
  (str command
       (when scope (str " on " scope))
       (when caller (str " by " caller))
       " (waiting " (quot (long waiting-ms) 1000) " s)"))

(defn rejection-message
  "Caller-facing text for an `admit!` rejection, naming the calls that hold
   the lane."
  [canonical {:keys [rejected lane running waiting permits retry-after-ms waited-ms occupants
                     queued scope-capped]}]
  (str canonical " was not started: carto's " (name lane) " lane is at capacity ("
       running "/" permits " running, " waiting " waiting"
       (when (= :wait-timeout rejected) (str ", waited " waited-ms " ms"))
       ")."
       (when scope-capped
         (str " Scope " scope-capped " already holds its per-scope share of the lane,"
              " kept so one scope cannot starve the others."))
       (when (seq occupants)
         (str " Held by: " (str/join "; " (map describe-occupant occupants)) "."))
       (when (seq queued)
         (str " Queued: " (str/join "; " (map describe-queued queued)) "."))
       " Nothing ran and nothing changed. Retry in about "
       (long (Math/ceil (/ (double retry-after-ms) 1000.0))) " s"
       (when (#{:heavy :index} lane)
         ", or narrow the call (:paths, :file, :limit) or use a cheaper command")
       ". command='status' lists the lane occupants."))

(defn snapshot
  "Per-lane load, counters and occupants: {lane {:permits :running :waiting
   :max-waiting :wait-ms :admitted :rejected-full :rejected-wait :timed-out
   :occupants [OccupantView..]}}."
  []
  (into (sorted-map)
        (map (fn [k]
               (let [l (lane k)]
                 [k (merge (load-of l)
                           (select-keys (:cfg l) [:max-waiting :wait-ms])
                           @(:stats l))])))
        (keys default-lanes)))

(defn busy-lanes
  "Pure. `snap` (the shape of `snapshot`) restricted to the :index lane plus
   every lane with a running or waiting call."
  [snap]
  (into (sorted-map)
        (filter (fn [[k v]]
                  (or (= :index k)
                      (pos? (long (:running v 0)))
                      (pos? (long (:waiting v 0))))))
        snap))

(defn lanes-view
  "`busy-lanes` over the live `snapshot`: what `carto status` reports."
  []
  (busy-lanes (snapshot)))

;; =============================================================================
;; Cooperative cancellation
;; =============================================================================

(def ^:dynamic *cancel-token*
  "An AtomicBoolean set when the caller of the current carto call has given up
   on it, or nil outside a bounded call."
  nil)

(defn new-token
  "A fresh cancel token."
  []
  (AtomicBoolean. false))

(defn cancel!
  "Ask the work holding `token` to stop."
  [^AtomicBoolean token]
  (when token (.set token true))
  nil)

(def ^:dynamic *outer-cancel-tokens*
  "The cancel tokens of the calls enclosing the current one, outermost first.
   A nested call takes its OWN token (`call-tokens`), so its own timeout can
   cancel it without cancelling the parent, while a cancelled parent still
   cancels it through this chain."
  [])

(defn token-cancelled?
  "True when `token` or any of `outer` (cancel tokens) has been set."
  [^AtomicBoolean token outer]
  (boolean (or (some-> token .get)
               (some (fn [^AtomicBoolean t] (some-> t .get)) outer))))

(defn call-tokens
  "The cancel tokens for a call about to start: {:token <fresh token>
   :outer <the enclosing calls' tokens>}. Every call owns its token, nested
   or not, so a call whose caller gave up is always marked: before this, a
   nested call shared its parent's token and a timeout could not cancel it,
   which left its file locks with a live-looking holder that no waiter
   reclaimed (tool an earlier bug report)."
  []
  {:token (new-token)
   :outer (cond-> (vec *outer-cancel-tokens*)
            *cancel-token* (conj *cancel-token*))})

(defn cancelled?
  "True when the current call's caller, or the caller of any call enclosing
   it, has given up on it."
  []
  (token-cancelled? *cancel-token* *outer-cancel-tokens*))

(defn check-cancelled!
  "Throw `:carto/cancelled` when the current call has been cancelled; a no-op
   otherwise. Cheap enough for the body of a per-file or per-node loop."
  []
  (when (cancelled?)
    (throw (ex-info "carto call cancelled: its caller's time budget ran out"
                    {:tag :carto/cancelled}))))
