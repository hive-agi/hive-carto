;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store
  "Action Algebra — Datahike persistence for the ActionLog.

   A STANDALONE datahike store (own DB path, own store-id, own
   connection), separate from the KG store — same separate-domain pattern
   as `done-archive.store`, which it mirrors. Standalone means the log's
   append-mostly, naturally-serialized writes never contend with the KG's
   writes, so datahike's single-writer model is a good fit here even though
   it is the wrong fit for carto's parallel-scan slot (which stays
   datalevin).

   Datahike buys the second temporal axis: `as-of`/`since`/`history` over
   the log itself, on top of the logical undo-tree the commit DAG already
   provides.

   ActionCommit values (Action / CartoPatch are EDN maps with
   `:adt/type`+`:adt/variant`) round-trip via `pr-str` / `clojure.edn/read-string`
   into the `*-edn` string columns.

   This ns is the connection + ActionLog API facade. Two concerns are
   dependency-inverted into sibling namespaces (CARTO-RBT-A1s) — both stay
   pure by taking this ns's `query`/`transact!` as arguments:
     - `store.blobs` — the content-addressed snapshot blob store (dedup).
     - `store.refs`  — named refs over the log; HEAD is the ref \"HEAD\", with a
                       legacy `:log/head` read-fallback for pre-A1 on-disk DBs.

   SPACE (incident 20261125132658-7db58723). A file store is collected
   in-process (`run-storage-gc!`) every `:interval-ms` (2h) keeping no days,
   by ONE JVM-wide daemon watcher (`start-watcher!`, idempotent; `close!`
   stops it) that reads the open store on every tick, bounded and fail-soft.
   The watcher also measures the store every `:check-interval-ms`: above
   `:cap-bytes` it forces a pass at once (single flight, then a blob sweep,
   then a capped exponential backoff while it stays over), above
   `:hard-cap-bytes` commits nothing could undo are not persisted and
   `append-commit!` answers an explicit skip. Snapshot bodies are gzip files
   beside the store (`store.blob-files`), and a commit with its HEAD move is
   one transaction. See `default-gc-policy` for the knobs."
  (:require [datahike.api :as d]
            [datahike.norm.norm :as norm]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.resolve :as lazy]
            [hive-carto.artisan.action-algebra.store.blobs :as blobs]
            [hive-carto.artisan.action-algebra.store.blob-files :as blob-files]
            [hive-carto.artisan.action-algebra.store.refs :as refs]
            [hive-carto.cartography.verify.certificate :as cert]
            [malli.core :as m]))

;; =============================================================================
;; Connection state
;; =============================================================================

(defonce ^:private conn-atom (atom nil))

(defn absolute-path
  "`p` as an absolute path string. A relative `p` resolves against the
   `user.dir` property read NOW (explicitly: `java.io.File` caches the
   startup value, so the property is the only cwd a JVM can observe)."
  [p]
  (let [f (io/file p)]
    (.getAbsolutePath
     (if (.isAbsolute f) f (io/file (System/getProperty "user.dir") (str p))))))

(m/=> absolute-path [:=> [:cat [:string {:min 1}]] :string])

(defn resolve-default-db-path
  "The action-log store path, ABSOLUTE. With the carto data-dir port set (the
   `hive.carto.data-dir` system property, which
   `hive-carto.cartography.worktree.archive/data-root` also reads), it is
   `<data-dir>/action-log/datahike`. Otherwise it falls back to
   `data/action-log/datahike` made absolute against `user.dir` at call time.
   The store calls this ONCE, at namespace init (`init-db-path`), so the path
   never follows a later cwd change. A cwd-relative path is never handed to
   datahike: the live journal broke when its relative directory vanished under
   an open connection."
  []
  (absolute-path
   (if-let [dir (not-empty (System/getProperty "hive.carto.data-dir"))]
     (str (io/file dir "action-log" "datahike"))
     (str (io/file "data" "action-log" "datahike")))))

(defonce ^:private init-db-path
  ;; Derived ONCE, when the namespace first loads: an absolute path that a
  ;; later cwd change cannot move.
  (resolve-default-db-path))

(defonce ^:private db-path-atom (atom init-db-path))

;; =============================================================================
;; Configuration
;; =============================================================================

(defn- make-config
  [db-path]
  (let [store-id (java.util.UUID/nameUUIDFromBytes
                  (.getBytes "hive-knowledge-action-log"))]
    {:store {:backend :file
             :path db-path
             :id store-id}
     :schema-flexibility :read
     :index :datahike.index/persistent-set}))

(defn make-mem-config
  "In-memory Datahike configuration (for tests)."
  [id-suffix]
  (let [store-id (java.util.UUID/nameUUIDFromBytes
                  (.getBytes (str "hive-knowledge-action-log-test-" id-suffix)))]
    {:store {:backend :memory
             :id store-id}
     :schema-flexibility :read
     :index :datahike.index/persistent-set}))

(def DatahikeConfig
  "A datahike store config, as `make-config` / `make-mem-config` build it."
  [:map
   [:store [:map [:backend [:enum :file :memory]] [:id uuid?] [:path {:optional true} :string]]]
   [:schema-flexibility :keyword]
   [:index :keyword]])

(def Conn
  "A live datahike connection (derefable to the current db)."
  [:fn {:error/message "a datahike connection"} #(instance? clojure.lang.IDeref %)])

(def Db
  "A datahike database value: current, as-of, since or history."
  [:fn {:error/message "a datahike db"} #(instance? datahike.db.interface.IDB %)])

(def TxOrTime
  "A datahike transaction id or a wall-clock instant."
  [:or :int inst?])

(def Query
  "A datalog query, vector or map form."
  [:or [:vector :any] [:map-of :keyword :any]])

(def CommitId
  "An ActionCommit id. The log mints UUID strings."
  :string)

(def Commit
  "A rehydrated ActionCommit as `entity->commit` returns it; the keys that the
   store always fills. `:commit/snapshot` is `{path -> content|::absent}`."
  [:map
   [:commit/id CommitId]
   [:commit/parent-id [:maybe CommitId]]
   [:commit/merge-parent-id [:maybe CommitId]]
   [:commit/certificate :map]
   [:commit/snapshot [:map-of :any :any]]])

(m/=> make-mem-config [:=> [:cat :any] DatahikeConfig])

(defn set-db-path!
  "Override the database path/config. Must be called before first
   ensure-conn!. Accepts a string path or a Datahike config map. A non-blank
   string path is made absolute HERE, once (`absolute-path`), so a later cwd
   change cannot move it (a blank one is kept, for `ensure-conn!` to refuse)."
  [path-or-config]
  (when @conn-atom
    (throw (ex-info "Cannot change db-path after connection is open"
                    {:current-path @db-path-atom :requested path-or-config})))
  (reset! db-path-atom (if (and (string? path-or-config) (seq path-or-config))
                         (absolute-path path-or-config)
                         path-or-config)))

(defn current-db-path
  "The path (or config map) the store opens: `set-db-path!`'s value, else the
   absolute path derived once at namespace init."
  []
  @db-path-atom)

(m/=> current-db-path [:=> [:cat] [:or :string DatahikeConfig]])

(m/=> resolve-default-db-path [:=> [:cat] [:and :string [:fn #(.isAbsolute (io/file %))]]])

(m/=> set-db-path! [:=> [:cat [:or :string DatahikeConfig]] [:or :string DatahikeConfig]])

(defn- resolve-config []
  (let [v @db-path-atom]
    (if (map? v) v (make-config v))))

(defn- validate-file-path! [cfg]
  (when (= :file (get-in cfg [:store :backend]))
    (let [db-path (get-in cfg [:store :path])]
      (when (or (nil? db-path) (= "" db-path))
        (throw (ex-info "Datahike file backend requires :store :path" {:cfg cfg})))
      (let [dir (io/file db-path)]
        (when-not (.exists dir)
          (log/info "Creating action-log directory" {:path db-path})
          (.mkdirs dir)))))
  cfg)

;; =============================================================================
;; Connection lifecycle
;; =============================================================================

(def norms-resource-path
  "Canonical location of the ActionCommit norm set. hive-carto owns the
   aggregate, so it ships the aggregate's schema."
  "hive_carto/norms/action-log")

(def legacy-norms-resource-path
  "Pre-ownership location. Read-only fallback for classpaths still supplying
   the norm set from hive-knowledge."
  "hive_knowledge/norms/action-log")

(defn norms-resource
  "Resolve the action-log norm directory, canonical location first. nil when
   neither is on the classpath."
  []
  (or (io/resource norms-resource-path)
      (io/resource legacy-norms-resource-path)))

(m/=> norms-resource [:=> [:cat] [:maybe [:fn #(instance? java.net.URL %)]]])

;; =============================================================================
;; Storage GC — bounded, fail-soft, at most once per interval
;; =============================================================================
;;
;; Every transaction rewrites copy-on-write index nodes; the superseded ones
;; stay on disk until `datahike.api/gc-storage` runs. Nothing in-process ran
;; it, and the daily sidecar (hive-datahike-gc, keep 7d) let this log reach
;; 50G. So `ensure-conn!` starts one pass on a
;; daemon thread after the conn opens:
;;
;;   - at most once per `:interval-ms`, by a stamp file beside the store
;;     (`<db-path>.gc-stamp`, outside datahike's own directory);
;;   - it keeps `:keep-days` of commit snapshots and never deletes a node
;;     younger than `:min-age-ms` (the floor that makes collecting under a
;;     live writer safe — the sidecar runs the same policy);
;;   - it is NOT run under `with-history-lock`: a GC of a large store takes
;;     minutes, and holding the lock every commit takes would stall every
;;     write-form for that long. The floor already keeps every node an
;;     in-flight `append-commit!` can reach;
;;   - it is bounded: the boot path never waits for it, and the pass gives up
;;     waiting after `:timeout-ms` (reported as :timeout; datahike's GC cannot
;;     be cancelled, so it finishes on its own, its future stays registered
;;     in `gc-state :in-flight`, and `gc-gate` starts no second one beside it);
;;   - decisions are pure fns over values (`gc-gate`, `gc-trigger`,
;;     `next-backoff-ms`, `backoff-after`, `blob-sweep-plan`,
;;     `hard-cap-decision`); effects live in small `!` fns;
;;   - it is fail-soft: any error is logged and reported, never thrown.

(def default-gc-policy
  "Storage-GC policy of the action-log store.
     :enabled?          false turns the in-process GC off
     :keep-days         commit snapshots younger than this many days survive.
                        0: nothing reads an old commit snapshot (as-of and
                        history read the HEAD's temporal indexes), so a
                        retained window only keeps superseded index nodes
                        (incident 20261125132658-7db58723)
     :min-age-ms        index nodes younger than this survive, whatever their age
                        says: the floor that makes a pass under a live writer safe
     :interval-ms       a pass starts at most once per this long (stamp file)
     :delay-ms          how long after the open the first pass starts, so boot
                        never competes with it and a short-lived JVM runs none
     :timeout-ms        longest a pass is waited on before it is reported :timeout
     :check-interval-ms how often the watcher wakes to measure the store and
                        start a pass that is due
     :cap-bytes         store bytes (datahike dir + blob files) above which a
                        keep-days-0 pass is forced at once, with a loud warning
     :hard-cap-bytes    store bytes above which the log degrades: commits that
                        nothing could undo are not persisted
     :backoff-base-ms   wait before the next FORCED pass when a forced pass plus
                        the blob sweep left the store over its cap; doubled per
                        consecutive miss, reset once a check is under the cap
     :backoff-max-ms    the ceiling of that wait
     :gc-fn             (conn remove-before opts) -> GC result or a deref-able of one;
                        nil uses `datahike.api/gc-storage`"
  {:enabled?          true
   :keep-days         0
   :min-age-ms        (* 60 60 1000)
   :interval-ms       (* 2 60 60 1000)
   :delay-ms          (* 5 60 1000)
   :timeout-ms        (* 30 60 1000)
   :check-interval-ms (* 10 60 1000)
   :cap-bytes         (* 10 1000 1000 1000)
   :hard-cap-bytes    (* 20 1000 1000 1000)
   :backoff-base-ms   (* 2 60 60 1000)
   :backoff-max-ms    (* 24 60 60 1000)
   :gc-fn             nil})

(def GcPolicy
  [:map
   [:enabled? :boolean]
   [:keep-days [:int {:min 0}]]
   [:min-age-ms [:int {:min 0}]]
   [:interval-ms [:int {:min 0}]]
   [:delay-ms [:int {:min 0}]]
   [:timeout-ms [:int {:min 1}]]
   [:check-interval-ms {:optional true} [:int {:min 1}]]
   [:cap-bytes {:optional true} [:int {:min 0}]]
   [:hard-cap-bytes {:optional true} [:int {:min 0}]]
   [:backoff-base-ms {:optional true} [:int {:min 1}]]
   [:backoff-max-ms {:optional true} [:int {:min 1}]]
   [:gc-fn [:maybe ifn?]]])

(defonce ^:private gc-policy-overrides (atom {}))

(defn set-gc-policy!
  "Override storage-GC policy keys for this JVM (merged over config). An empty
   map restores the configured policy. -> the overrides now in force."
  [overrides]
  (reset! gc-policy-overrides (or overrides {})))

(m/=> set-gc-policy! [:=> [:cat [:maybe :map]] :map])

(defn- config-value
  "`hive-mcp` config-file value for `dotted-key`, else env var `env-var`."
  [dotted-key env-var]
  (let [v (or (when-let [get-val (lazy/try-resolve 'hive-mcp.config.core/get-config-value)]
                (try (get-val dotted-key) (catch Throwable _ nil)))
              (System/getenv env-var))]
    (when-not (and (string? v) (str/blank? v)) v)))

(defn- as-long [v]
  (cond (int? v)    (long v)
        (string? v) (parse-long (str/trim v))
        :else       nil))

(defn- as-bool [v]
  (cond (boolean? v) v
        (string? v)  (case (str/lower-case (str/trim v))
                       ("false" "off" "no" "0" "disabled") false
                       ("true" "on" "yes" "1" "enabled")   true
                       nil)
        :else        nil))

(defn resolve-gc-policy
  "The storage-GC policy in force: `set-gc-policy!` overrides > hive-mcp
   config.edn > env > `default-gc-policy`. Unparseable or out-of-range values
   fall back to the default.
     cartography.action-log-gc-enabled          HIVE_CARTO_ACTION_LOG_GC
     cartography.action-log-gc-keep-days        HIVE_CARTO_ACTION_LOG_GC_KEEP_DAYS
     cartography.action-log-gc-min-age-minutes  HIVE_CARTO_ACTION_LOG_GC_MIN_AGE_MIN
     cartography.action-log-gc-interval-minutes HIVE_CARTO_ACTION_LOG_GC_INTERVAL_MIN
     cartography.action-log-cap-gb              HIVE_CARTO_ACTION_LOG_CAP_GB
     cartography.action-log-hard-cap-gb         HIVE_CARTO_ACTION_LOG_HARD_CAP_GB"
  []
  (let [enabled  (as-bool (config-value "cartography.action-log-gc-enabled" "HIVE_CARTO_ACTION_LOG_GC"))
        keep     (as-long (config-value "cartography.action-log-gc-keep-days" "HIVE_CARTO_ACTION_LOG_GC_KEEP_DAYS"))
        floor    (as-long (config-value "cartography.action-log-gc-min-age-minutes" "HIVE_CARTO_ACTION_LOG_GC_MIN_AGE_MIN"))
        interval (as-long (config-value "cartography.action-log-gc-interval-minutes" "HIVE_CARTO_ACTION_LOG_GC_INTERVAL_MIN"))
        cap      (as-long (config-value "cartography.action-log-cap-gb" "HIVE_CARTO_ACTION_LOG_CAP_GB"))
        hard     (as-long (config-value "cartography.action-log-hard-cap-gb" "HIVE_CARTO_ACTION_LOG_HARD_CAP_GB"))
        gb       (fn [n] (* (long n) 1000 1000 1000))]
    (merge default-gc-policy
           (cond-> {}
             (some? enabled)                     (assoc :enabled? enabled)
             (and keep (<= 0 keep 3650))         (assoc :keep-days keep)
             (and floor (<= 0 floor 100000))     (assoc :min-age-ms (* floor 60 1000))
             (and interval (<= 1 interval 10080)) (assoc :interval-ms (* interval 60 1000))
             (and cap (<= 1 cap 100000))         (assoc :cap-bytes (gb cap))
             (and hard (<= 1 hard 100000))       (assoc :hard-cap-bytes (gb hard)))
           @gc-policy-overrides)))

(m/=> resolve-gc-policy [:=> [:cat] GcPolicy])

(defn gc-stamp-file
  "The file recording when the store at `db-path` last started a GC pass. It
   sits BESIDE the datahike directory, never inside it."
  ^java.io.File [db-path]
  (io/file (str db-path ".gc-stamp")))

(m/=> gc-stamp-file [:=> [:cat [:string {:min 1}]] [:fn #(instance? java.io.File %)]])

(defn- read-stamp [^java.io.File f]
  (try (when (.exists f) (parse-long (str/trim (slurp f))))
       (catch Throwable _ nil)))

;; -----------------------------------------------------------------------------
;; Pure decisions of the storage-GC watcher (values in, values out)
;; -----------------------------------------------------------------------------

(def Backoff
  "The wait in force before the next FORCED pass: its length and when it ends."
  [:map [:ms [:int {:min 1}]] [:until :int]])

(defn interval-due?
  "True when an interval pass is due at `now`: no stamp yet, or the stamp is
   at least `interval-ms` old."
  [last-stamp now interval-ms]
  (or (nil? last-stamp) (>= (- now last-stamp) interval-ms)))

(m/=> interval-due? [:=> [:cat [:maybe :int] :int :int] :boolean])

(defn backoff-active?
  "True while `backoff` still holds at `now`."
  [backoff now]
  (boolean (and backoff (< now (:until backoff)))))

(m/=> backoff-active? [:=> [:cat [:maybe Backoff] :int] :boolean])

(def GateState
  "What the gate reads of the watcher: a GC future still running, the backoff."
  [:map [:in-flight? :boolean] [:backoff [:maybe Backoff]]])

(def GateInput
  "What the gate reads of the store and policy at this tick."
  [:map [:file-store? :boolean] [:enabled? :boolean] [:over-cap? :boolean] [:due? :boolean]])

(defn gc-gate
  "Why this tick runs no pass, or nil when it runs one. A pass is single
   flight: while datahike's GC future still runs (a timed-out pass keeps
   collecting) nothing starts beside it. Over the cap a pass is forced unless
   a backoff holds; an interval pass runs whenever its stamp is due."
  [{:keys [in-flight? backoff]} {:keys [file-store? enabled? over-cap? due?]} now]
  (let [forced? (and over-cap? (not (backoff-active? backoff now)))]
    (cond (not file-store?) :not-a-file-store
          (not enabled?)    :disabled
          in-flight?        :in-flight
          (or forced? due?) nil
          over-cap?         :backoff
          :else             :not-due)))

(m/=> gc-gate [:=> [:cat GateState GateInput :int]
               [:maybe [:enum :not-a-file-store :disabled :in-flight :backoff :not-due]]])

(defn gc-trigger
  "What a pass the gate let through is: :cap (forced, keep-days 0) when the
   store is over its cap with no backoff holding, else :interval."
  [{:keys [backoff]} {:keys [over-cap?]} now]
  (if (and over-cap? (not (backoff-active? backoff now))) :cap :interval))

(m/=> gc-trigger [:=> [:cat GateState GateInput :int] [:enum :cap :interval]])

(defn next-backoff-ms
  "The wait before the next FORCED pass after a check found the store
   `over?` its cap: nil once it is under (the backoff resets), `base-ms` for
   the first miss, then double the previous wait, never above `max-ms`."
  [prev-ms over? base-ms max-ms]
  (when over?
    (min max-ms (if prev-ms (* 2 prev-ms) base-ms))))

(m/=> next-backoff-ms [:=> [:cat [:maybe [:int {:min 1}]] :boolean [:int {:min 1}] [:int {:min 1}]]
                       [:maybe [:int {:min 1}]]])

(defn backoff-after
  "The backoff in force after a pass of `trigger` left the store `over?` its
   cap at `now`. Only a forced (:cap) pass that missed grows it; any check
   under the cap clears it; an interval pass over the cap leaves it alone."
  [backoff trigger over? now {:keys [backoff-base-ms backoff-max-ms]}]
  (cond (not over?)        nil
        (not= :cap trigger) backoff
        :else (let [ms (next-backoff-ms (:ms backoff) true backoff-base-ms backoff-max-ms)]
                {:ms ms :until (+ now ms)})))

(m/=> backoff-after [:=> [:cat [:maybe Backoff] [:enum :cap :interval] :boolean :int
                           [:map [:backoff-base-ms [:int {:min 1}]] [:backoff-max-ms [:int {:min 1}]]]]
                     [:maybe Backoff]])

(defn blob-sweep-plan
  "The blob files to delete: every `files` entry (a `blob-files/BlobEntry`)
   whose hash no commit references and that is at least `min-age-ms` old at
   `now`. A younger file may belong to a commit still between its blob write
   and its transaction, so it is kept whatever its hash."
  [referenced files now min-age-ms]
  (into []
        (comp (filter #(<= (:mtime-ms %) (- now min-age-ms)))
              (remove #(contains? referenced (:hash %)))
              (map :path))
        files))

(m/=> blob-sweep-plan [:=> [:cat [:set :string] [:sequential blob-files/BlobEntry] :int [:int {:min 0}]]
                       [:vector :string]])

(defn hard-cap-decision
  "Whether a commit is persisted: :persist, or :skip while the store is
   `degraded?` (above its hard cap) and nothing could undo the commit."
  [degraded? undoable?]
  (if (and degraded? (not undoable?)) :skip :persist))

(m/=> hard-cap-decision [:=> [:cat :boolean :boolean] [:enum :persist :skip]])

(defn backoff-log-event
  "The [level message] a move of the backoff from `old` to `new` logs: one
   WARN per step (a forced pass that left the store over its cap), one INFO
   when it resets, nothing while it holds."
  [old new]
  (cond (= old new) []
        (some? new)  [[:warn "ACTION-LOG STORE STILL ABOVE ITS SIZE CAP after a forced GC and blob sweep; backing off the next forced pass"]]
        :else        [[:info "action-log store back under its size cap; forced-GC backoff reset"]]))

(m/=> backoff-log-event [:=> [:cat [:maybe Backoff] [:maybe Backoff]]
                         [:vector [:tuple [:enum :warn :info] :string]]])

(defn gate-input
  "The gate's view of a file store measured as `size` at `now`, given its
   last stamp."
  [policy size last-stamp now]
  {:file-store? true
   :enabled?    (boolean (:enabled? policy))
   :over-cap?   (:over-cap? size)
   :due?        (interval-due? last-stamp now (:interval-ms policy))})

(m/=> gate-input [:=> [:cat :map [:map [:over-cap? :boolean]] [:maybe :int] :int] GateInput])

(defn pass-policy
  "The policy a pass of `trigger` runs with: a forced (:cap) pass keeps no
   days, whatever the policy says."
  [policy trigger]
  (cond-> policy (= :cap trigger) (assoc :keep-days 0)))

(m/=> pass-policy [:=> [:cat :map [:enum :cap :interval]] :map])

(defn- store-stats
  "Files and bytes under the store directory `path` plus its blob files
   (`blob-files/blobs-root`, beside it)."
  [path]
  (let [fs    (filter #(.isFile ^java.io.File %)
                      (concat (file-seq (io/file path))
                              (file-seq (blob-files/blobs-root path))))
        bytes (long (reduce + 0 (map #(.length ^java.io.File %) fs)))]
    {:files (count fs)
     :bytes bytes
     :gb    (/ (double bytes) 1e9)}))

(defonce ^:private size-state
  ;; {:bytes n :checked-at ms :over-cap? bool :degraded? bool}
  (atom {}))

(defn degraded?
  "True while the newest size check of the OPEN store's path found it above
   `:hard-cap-bytes`: the log then skips persisting commits nothing could
   undo. A check of another path (a store since swapped) does not count."
  []
  (let [{:keys [path] :as s} @size-state]
    (boolean (and (:degraded? s) (= path (current-db-path))))))

(m/=> degraded? [:=> [:cat] :boolean])

(defn size-verdict
  "The caps verdict for a store of `bytes` under `policy`."
  [bytes {:keys [cap-bytes hard-cap-bytes]}]
  {:bytes     bytes
   :over-cap? (boolean (and cap-bytes (> bytes cap-bytes)))
   :degraded? (boolean (and hard-cap-bytes (> bytes hard-cap-bytes)))})

(m/=> size-verdict [:=> [:cat :int :map] [:map [:bytes :int] [:over-cap? :boolean] [:degraded? :boolean]]])

(defn size-log-events
  "The [level message] pairs a move from verdict `prev` to `now` logs: one
   per crossing of a cap, none while the store stays on the same side."
  [prev now]
  (cond-> []
    (and (:degraded? now) (not (:degraded? prev)))
    (conj [:error "ACTION-LOG STORE ABOVE ITS HARD CAP: commits that cannot be undone are no longer persisted until it shrinks"])
    (and (:degraded? prev) (not (:degraded? now)))
    (conj [:warn "action-log store back under its hard cap; every commit is persisted again"])
    (and (:over-cap? now) (not (:over-cap? prev)))
    (conj [:warn "ACTION-LOG STORE ABOVE ITS SIZE CAP: forcing a keep-days-0 storage GC"])
    (and (:over-cap? prev) (not (:over-cap? now)))
    (conj [:info "action-log store back under its size cap"])))

(m/=> size-log-events [:=> [:cat :map :map] [:vector [:tuple [:enum :error :warn :info] :string]]])

(defn- log-events!
  "Log each [level message] of `events` with `data`."
  [events data]
  (doseq [[level msg] events]
    (case level
      :error (log/error msg data)
      :warn  (log/warn msg data)
      :info  (log/info msg data))))

(defn check-store-size!
  "Measure the file store at `path` against `policy`'s caps and record the
   verdict (`degraded?` reads it). Every measurement replaces the last, so the
   log degrades only while the newest check is above the hard cap. Logs once
   per crossing of a cap, not once per check.
   -> {:bytes :over-cap? :degraded?}"
  [path policy]
  (let [verdict (size-verdict (:bytes (store-stats path)) policy)
        prev    (when (= path (:path @size-state)) @size-state)]
    (reset! size-state (assoc verdict :path path :checked-at (System/currentTimeMillis)))
    (log-events! (size-log-events prev verdict) (assoc (select-keys policy [:cap-bytes :hard-cap-bytes])
                                                       :path path :bytes (:bytes verdict)))
    verdict))

(m/=> check-store-size!
  [:=> [:cat :string :map] [:map [:bytes :int] [:over-cap? :boolean] [:degraded? :boolean]]])

(defonce ^:private gc-state
  ;; JVM-wide watcher state, independent of which connection is open:
  ;;   :in-flight  the future of the datahike GC still collecting, or nil
  ;;   :backoff    the Backoff before the next forced pass, or nil
  ;;   :last       the newest pass result
  ;;   :first      a promise the watcher's first tick delivers (await-storage-gc)
  (atom {}))

(defn last-storage-gc
  "The result of the last storage-GC pass this JVM started, nil if none."
  []
  (:last @gc-state))

(m/=> last-storage-gc [:=> [:cat] [:maybe :map]])

(defn last-tick
  "The result of the watcher's newest tick (a skip included), nil if none."
  []
  (:tick @gc-state))

(m/=> last-tick [:=> [:cat] [:maybe :map]])

(defn await-storage-gc
  "Wait at most `timeout-ms` for the watcher's first tick of the newest open,
   then -> `last-storage-gc`."
  [timeout-ms]
  (when-let [p (:first @gc-state)]
    (deref p (long timeout-ms) nil))
  (last-storage-gc))

(m/=> await-storage-gc [:=> [:cat :int] [:maybe :map]])

(defn gc-in-flight?
  "True while the datahike GC future of an earlier pass is still collecting."
  []
  (boolean (some-> (:in-flight @gc-state) realized? not)))

(m/=> gc-in-flight? [:=> [:cat] :boolean])

(defn gc-plan
  "The pure inputs of one pass at `now`: the cutoff and the log base."
  [path {:keys [keep-days min-age-ms]} now]
  {:path          path
   :remove-before (java.util.Date. (- now (* (long keep-days) 24 60 60 1000)))
   :keep-days     keep-days
   :min-age-ms    min-age-ms})

(m/=> gc-plan [:=> [:cat :string GcPolicy :int]
               [:map [:path :string] [:remove-before inst?] [:keep-days :int] [:min-age-ms :int]]])

(defn gc-outcome
  "The pass result for what the timed wait answered: `v` is the GC's value,
   ::timeout, or an err Result of a GC that threw."
  [base v]
  (cond (= ::timeout v) (assoc base :status :timeout :removed 0)
        (r/err? v)      (assoc base :status :error :removed 0 :error (:message v))
        :else           (assoc base :status :done :removed (if (coll? (:ok v)) (count (:ok v)) 0))))

(m/=> gc-outcome [:=> [:cat :map :any]
                  [:map [:status [:enum :done :timeout :error]] [:removed [:int {:min 0}]]]])

(defn- gate-state
  "The gate's view of the watcher now."
  []
  {:in-flight? (gc-in-flight?) :backoff (:backoff @gc-state)})

(defn- update-backoff!
  "Move the backoff after a pass (or check) of `trigger` found the store
   `over?` its cap at `now`, logging each step once. -> the backoff in force."
  [trigger over? now policy]
  (let [[old new] (swap-vals! gc-state update :backoff backoff-after trigger over? now policy)]
    (log-events! (backoff-log-event (:backoff old) (:backoff new))
                 {:backoff (:backoff new) :cap-bytes (:cap-bytes policy)})
    (:backoff new)))

(defn- launch-gc!
  "Start datahike's GC for `plan` on a future and register it as the pass in
   flight, so no tick starts a second one beside it until it is realized. The
   future answers a Result; a bare IDeref (datahike's answer) is waited on
   inside it, so the budget can cut the wait short. -> the future."
  [conn gc-fn {:keys [remove-before min-age-ms]}]
  (let [fut (future (r/try-effect* :gc/failed
                      (let [p (gc-fn conn remove-before {:min-age-ms min-age-ms})]
                        (if (instance? clojure.lang.IDeref p) @p p))))]
    (swap! gc-state assoc :in-flight fut)
    fut))

(defn- log-gc-outcome!
  "Log a finished pass at its level. -> `r`."
  [r]
  (case (:status r)
    :done    (log/info "action-log storage GC: done" r)
    :timeout (log/warn "action-log storage GC: still running past its budget; no second pass starts beside it" r)
    :error   (log/warn "action-log storage GC failed; the store keeps working" r))
  r)

(defn- await-gc
  "Wait at most `timeout-ms` for the pass `fut`, then -> its outcome over
   `base`, with the elapsed :ms since `t0` and, once done, the :after stats."
  [fut base timeout-ms t0]
  (let [r (gc-outcome base (deref fut (long timeout-ms) ::timeout))]
    (cond-> (assoc r :ms (- (System/currentTimeMillis) t0))
      (= :done (:status r)) (assoc :after (store-stats (:path base))))))

(defn run-storage-gc!
  "Run one storage-GC pass over `conn`, whose file store lives at `path`,
   with `policy`. Waits at most `:timeout-ms`; a pass past it is reported
   :timeout and its future stays registered in flight (`gc-in-flight?`), so
   no second pass starts beside it. Never throws.
   -> {:status :done|:timeout|:error, :removed n, :before stats, :after stats,
       :remove-before inst, :ms n, :error msg}"
  [conn path {:keys [timeout-ms gc-fn] :as policy}]
  (let [t0   (System/currentTimeMillis)
        base (assoc (gc-plan path policy t0) :before (store-stats path))]
    (log/info "action-log storage GC: start" base)
    (-> (launch-gc! conn (or gc-fn d/gc-storage) base)
        (await-gc base timeout-ms t0)
        log-gc-outcome!)))

(m/=> run-storage-gc!
  [:=> [:cat :any :string GcPolicy]
   [:map [:status [:enum :done :timeout :error]] [:removed [:int {:min 0}]]]])

(defn snapshot-ref-hashes
  "The blob hashes one stored `:commit/snapshot-edn` string names. An
   unreadable string names none (it cannot pin anything it cannot name)."
  [snapshot-edn]
  (let [refs (r/rescue {} (edn/read-string snapshot-edn))]
    (into #{} (keep (fn [v] (when (map? v) (:blob/hash v)))) (when (map? refs) (vals refs)))))

(m/=> snapshot-ref-hashes [:=> [:cat [:maybe :string]] [:set :string]])

(defn- referenced-blob-hashes
  "Every blob hash a commit in `db` references. `:blob/hash` rows do not
   count: they are never retracted, so they would pin every file forever."
  [db]
  (into #{}
        (mapcat snapshot-ref-hashes)
        (d/q '[:find [?s ...] :where [_ :commit/snapshot-edn ?s]] db)))

(defn sweep-blobs!
  "Delete the blob files under `<path>.blobs` that no commit of `conn`'s
   current db references and that are older than `min-age-ms` at `now`
   (`blob-sweep-plan`). -> {:status :done :deleted n} or an :error result;
   never throws."
  [conn path now min-age-ms]
  (let [res (r/try-effect* :blob-sweep/failed
              (let [dead (blob-sweep-plan (referenced-blob-hashes (d/db conn))
                                          (blob-files/list-blobs (blob-files/blobs-root path))
                                          now min-age-ms)]
                (count (filter blob-files/delete-blob! dead))))]
    (if (r/ok? res)
      {:status :done :deleted (:ok res)}
      (do (log/warn "action-log blob sweep failed; the store keeps working" res)
          {:status :error :deleted 0 :error (:message res)}))))

(m/=> sweep-blobs! [:=> [:cat :any :string :int [:int {:min 0}]]
                    [:map [:status [:enum :done :error]] [:deleted [:int {:min 0}]]]])

(defn- measure!
  "Measure the store at `path` and let the backoff follow the verdict (it
   resets once the store is under its cap). -> the size verdict."
  [path policy now]
  (let [size (check-store-size! path policy)]
    (update-backoff! :interval (:over-cap? size) now policy)
    size))

(defn- run-gc-pass!
  "One pass of `trigger`: stamp, collect, sweep unreferenced old blobs,
   measure again and move the backoff. -> the pass result with :trigger,
   :sweep, :size and :backoff."
  [conn path policy trigger now]
  (spit (gc-stamp-file path) (str now))
  (let [r     (run-storage-gc! conn path (pass-policy policy trigger))
        sweep (sweep-blobs! conn path now (:min-age-ms policy))
        size  (check-store-size! path policy)]
    (assoc r :trigger trigger :sweep sweep :size size
           :backoff (update-backoff! trigger (:over-cap? size) now policy))))

(defn run-gc-tick!
  "One step of the storage-GC watcher over `conn`, whose file store lives at
   `path`, at time `now`. Measures the store (a directory walk), then asks
   `gc-gate`: no pass while an earlier GC future still collects; a forced
   keep-days-0 pass above `:cap-bytes` unless a backoff holds; an interval
   pass when the stamp is due. Every pass is followed by a blob sweep.
   -> the pass result (`run-gc-pass!`), or
      {:status :skipped :removed 0 :reason kw :size ..}"
  [conn path policy now]
  (let [size  (measure! path policy now)
        state (gate-state)
        input (gate-input policy size (read-stamp (gc-stamp-file path)) now)]
    (if-let [reason (gc-gate state input now)]
      {:status :skipped :removed 0 :reason reason :size size}
      (run-gc-pass! conn path policy (gc-trigger state input now) now))))

(m/=> run-gc-tick!
  [:=> [:cat :any :string GcPolicy :int] [:map [:status :keyword] [:removed [:int {:min 0}]]]])

(def ^:dynamic *watcher-clock*
  "The watcher's seams, read when it starts: `:now-ms` (-> epoch ms) and
   `:sleep!` (fn [ms wake]): wait up to `ms`, or until a permit of the
   Semaphore `wake` is released (a reopen wakes the watcher at once); it may
   throw InterruptedException. A test binds a virtual clock and a sleep that
   waits for its own go-ahead, so every tick runs on demand."
  {:now-ms #(System/currentTimeMillis)
   :sleep! (fn [ms ^java.util.concurrent.Semaphore wake]
             (.tryAcquire wake (long ms) java.util.concurrent.TimeUnit/MILLISECONDS)
             nil)})

(defonce ^:private watcher
  ;; THE storage-GC watcher of this JVM: {:thread t :stop? (atom bool)}, or nil.
  ;; One loop for every store this JVM opens; it reads the open connection and
  ;; path on every tick, so a reopen never leaves the JVM without one.
  (atom nil))

(defn- watcher-target
  "The store a tick works on, read NOW: {:conn :path} of the open FILE
   store, nil when none is open (or it is in memory)."
  []
  (let [conn @conn-atom
        cfg  (resolve-config)]
    (when (and conn (= :file (get-in cfg [:store :backend])))
      {:conn conn :path (get-in cfg [:store :path])})))

(defn- record-tick!
  "Record a tick's result: every tick becomes `last-tick`, a pass that ran
   becomes `last-storage-gc`, and the first tick after an open delivers the
   promise `await-storage-gc` waits on."
  [r]
  (swap! gc-state (fn [s] (cond-> (assoc s :tick r)
                            (not= :skipped (:status r)) (assoc :last r))))
  (some-> (:first @gc-state) (deliver r))
  r)

(defn- watcher-tick!
  "One tick over whatever store is open now, at `now`. A disabled policy or
   no open file store answers a skip. -> the tick's result."
  [now]
  (let [policy (resolve-gc-policy)
        target (watcher-target)]
    (record-tick!
     (cond (not (:enabled? policy)) {:status :skipped :removed 0 :reason :disabled}
           (nil? target)            {:status :skipped :removed 0 :reason :no-file-store}
           :else (run-gc-tick! (:conn target) (:path target) policy now)))))

(defn- watcher-loop
  "The watcher's body: wait `:delay-ms`, then tick every
   `:check-interval-ms` (or as soon as `wake` is released) until `stop?`.
   The only try in the GC path, at the thread boundary: a tick that throws is
   logged and the loop goes on; an interrupt ends it."
  [stop? wake {:keys [now-ms sleep!]}]
  (try
    (sleep! (:delay-ms (resolve-gc-policy)) wake)
    (while (not @stop?)
      (try (watcher-tick! (now-ms))
           (catch InterruptedException e (throw e))
           (catch Throwable t
             (log/warn "action-log storage GC tick failed; the watcher keeps going"
                       {:error (ex-message t)})))
      (when-not @stop?
        (sleep! (:check-interval-ms (resolve-gc-policy) (* 10 60 1000)) wake)))
    (catch InterruptedException _ nil)))

(defn watcher-alive?
  "True while this JVM's storage-GC watcher thread runs."
  []
  (boolean (some-> @watcher ^Thread (:thread) .isAlive)))

(m/=> watcher-alive? [:=> [:cat] :boolean])

(defn start-watcher!
  "Start this JVM's storage-GC watcher, once. Idempotent: while one runs, a
   second start is a no-op that wakes it and returns it, so a reopen in the
   middle of a pass never leaves the JVM without a watcher and the new store
   is ticked at once. -> {:thread t :stop? a :wake semaphore}"
  []
  (locking watcher
    (if (watcher-alive?)
      (do (.release ^java.util.concurrent.Semaphore (:wake @watcher)) @watcher)
      (let [stop? (atom false)
            wake  (java.util.concurrent.Semaphore. 0)
            seams *watcher-clock*
            t     (doto (Thread. ^Runnable #(watcher-loop stop? wake seams) "action-log-storage-gc")
                    (.setDaemon true))]
        (reset! watcher {:thread t :stop? stop? :wake wake})
        (.start t)
        @watcher))))

(m/=> start-watcher! [:=> [:cat] [:map [:thread :any] [:stop? :any]]])

(defn stop-watcher!
  "Stop this JVM's storage-GC watcher and wait at most `timeout-ms` for its
   thread to end. A GC future in flight finishes on its own (datahike's GC
   cannot be cancelled) and stays registered, so no new pass starts beside
   it. -> true when no watcher runs any more."
  ([] (stop-watcher! 5000))
  ([timeout-ms]
   (locking watcher
     (when-let [{:keys [^Thread thread stop?]} @watcher]
       (reset! stop? true)
       (.interrupt thread)
       (.join thread (long timeout-ms))
       (reset! watcher nil))
     (not (watcher-alive?)))))

(m/=> stop-watcher! [:function [:=> [:cat] :boolean] [:=> [:cat :int] :boolean]])

(defn maybe-start-storage-gc!
  "Make sure this JVM's storage-GC watcher runs once a FILE store `cfg` is
   open and the policy is enabled. The watcher is one JVM-wide loop
   (`start-watcher!`), so this never refuses: a watcher that already runs is
   reused, and it picks the new connection up on its next tick. Arms the
   promise `await-storage-gc` waits on. Returns at once; never throws.
   -> {:started? bool :reason kw}"
  [_conn cfg]
  (cond
    (not= :file (get-in cfg [:store :backend])) {:started? false :reason :not-a-file-store}
    (not (:enabled? (resolve-gc-policy)))       {:started? false :reason :disabled}
    :else
    (let [running? (watcher-alive?)]
      (swap! gc-state assoc :first (promise))
      (start-watcher!)
      {:started? true :reason (if running? :already-running :started)})))

(m/=> maybe-start-storage-gc!
  [:=> [:cat :any :map] [:map [:started? :boolean] [:reason :keyword]]])

(defn ensure-conn!
  "Initialize the action-log Datahike connection lazily. Schema is applied
   via norms (idempotent). Returns the connection.

   Refuses loudly when the norm set is unresolvable: an unschema'd conn would
   accept writes that silently read back wrong.

   After a FILE store opens, a storage-GC pass may start in the background
   (`maybe-start-storage-gc!`): at most once per `:interval-ms`, sooner when
   the store is over its size cap, never waited on here, and never able to
   fail the open."
  []
  (when (nil? @conn-atom)
    (let [cfg   (resolve-config)
          norms (norms-resource)]
      (log/info "Initializing action-log Datahike store" {:cfg cfg})
      (validate-file-path! cfg)
      (when (nil? norms)
        (throw (ex-info "action-log norms unresolvable — refusing an unschema'd store"
                        {:error     :store/norms-missing
                         :resources [norms-resource-path legacy-norms-resource-path]})))
      (when-not (d/database-exists? cfg)
        (when (= :file (get-in cfg [:store :backend]))
          (let [dir (io/file (get-in cfg [:store :path]))]
            (when (and (.exists dir) (.isDirectory dir) (empty? (.listFiles dir)))
              (.delete dir))))
        (log/info "Creating new Datahike action-log database" {:cfg cfg})
        (d/create-database cfg))
      (let [conn (d/connect cfg)]
        (norm/ensure-norms! conn norms)
        (reset! conn-atom conn)
        (maybe-start-storage-gc! conn cfg))))
  @conn-atom)

(m/=> ensure-conn! [:=> [:cat] Conn])

(defn close!
  "Close the connection, stop this JVM's storage-GC watcher and release
   resources. A GC future still in flight finishes on its own."
  []
  (stop-watcher!)
  (when-let [c @conn-atom]
    (log/info "Closing action-log Datahike store" {:path @db-path-atom})
    (try (d/release c)
         (catch Exception e
           (log/warn "Failed to release action-log conn" {:error (.getMessage e)})))
    (reset! conn-atom nil))
  nil)

(m/=> close! [:=> [:cat] :nil])

(defn reset-store!
  "NON-DESTRUCTIVE — close and reopen against the SAME on-disk DB.
   Destructive wipe lives on `delete-database!` (AXIOM: Never NUKE Data)."
  []
  (log/info "Reopening action-log Datahike store (non-destructive)" {:path @db-path-atom})
  (when-let [c @conn-atom]
    (try (d/release c) (catch Exception _ nil)))
  (reset! conn-atom nil)
  (ensure-conn!))

(m/=> reset-store! [:=> [:cat] Conn])

(defn delete-database!
  "DESTRUCTIVE — delete the action-log database from disk. Requires
   `confirm` = `:i-mean-it` (AXIOM: Never NUKE Data). Emits high-severity
   telemetry before and after."
  [confirm]
  (when-not (= confirm :i-mean-it)
    (throw (ex-info "delete-database! requires confirm=:i-mean-it"
                    {:passed-confirm confirm :backend :datahike :db-path @db-path-atom})))
  (log/error "[storage/destruction-fired] action-log.store delete-database! invoked"
             {:backend :datahike :db-path @db-path-atom
              :stacktrace (mapv str (.getStackTrace (Throwable.)))})
  (when-let [c @conn-atom]
    (try (d/release c) (catch Exception _ nil)))
  (let [cfg (resolve-config)]
    (when (d/database-exists? cfg)
      (d/delete-database cfg)))
  (reset! conn-atom nil)
  (log/error "[storage/destruction-completed] action-log.store database deleted"
             {:backend :datahike :db-path @db-path-atom})
  nil)

(m/=> delete-database! [:=> [:cat :any] :nil])

(defn reset-for-test!
  "Tear down connection and watcher, forget the watcher's backoff and size
   verdict, and reset path to the init-time default. Test fixtures only. A GC
   future still in flight stays registered until it finishes."
  []
  (close!)
  (reset! conn-atom nil)
  (swap! gc-state dissoc :backoff :first :last :tick)
  (reset! size-state {})
  (reset! db-path-atom init-db-path))

(m/=> reset-for-test! [:=> [:cat] :string])

;; =============================================================================
;; Raw data operations
;; =============================================================================

(defn branch-head-vanished?
  "True when `t` (or any cause under it) is datahike's \"Branch head vanished
   from the store\": the konserve branch key of an OPEN connection is gone,
   because the store directory was deleted underneath it."
  [t]
  (boolean
   (some (fn [^Throwable c]
           (or (= :branch-head-does-not-exist-in-store (:type (ex-data c)))
               (some-> (.getMessage c)
                       (.contains "Branch head vanished from the store"))))
         (take-while some? (iterate #(.getCause ^Throwable %) t)))))

(m/=> branch-head-vanished? [:=> [:cat :any] :boolean])

(defonce ^:private heal-lock (Object.))

(defn- heal-vanished-store!
  "Reopen the store once after `failed-conn` lost its branch head. Under a lock,
   and only when `failed-conn` is still the open connection: a concurrent
   writer that already healed it is not undone by a second reopen."
  [failed-conn ^Throwable cause]
  (locking heal-lock
    (when (identical? failed-conn @conn-atom)
      (log/warn "action-log branch head vanished from the store; reopening it and retrying the write once"
                {:path @db-path-atom :error (.getMessage cause)})
      (reset-store!))))

(defn transact!
  "Transact `tx-data` against the action log. When the write fails because the
   store's branch head vanished (its directory was deleted under the open
   connection), reopen the store with `reset-store!` ONCE and retry the write
   ONCE, with a warning. A failing retry, or any other error, is rethrown."
  [tx-data]
  (let [conn (ensure-conn!)]
    (try
      (d/transact conn tx-data)
      (catch Throwable t
        (if (branch-head-vanished? t)
          (do (heal-vanished-store! conn t)
              (d/transact (ensure-conn!) tx-data))
          (throw t))))))

(m/=> transact! [:=> [:cat [:sequential :any]] :map])

(defn db-snapshot [] (d/db (ensure-conn!)))

(m/=> db-snapshot [:=> [:cat] Db])

(defn query
  ([q] (d/q q (db-snapshot)))
  ([q & inputs] (apply d/q q (db-snapshot) inputs)))

(m/=> query [:=> [:cat Query [:* :any]] :any])

(defn pull-entity [pattern eid] (d/pull (db-snapshot) pattern eid))

(m/=> pull-entity [:=> [:cat [:sequential :any] :any] [:maybe :map]])

;; =============================================================================
;; Temporal queries (the datahike value-prop — second temporal axis)
;; =============================================================================

(defn history-db [] (d/history (db-snapshot)))
(defn as-of-db [tx-or-time] (d/as-of (db-snapshot) tx-or-time))
(defn since-db [tx-or-time] (d/since (db-snapshot) tx-or-time))

(m/=> history-db [:=> [:cat] Db])

(m/=> as-of-db [:=> [:cat TxOrTime] Db])

(m/=> since-db [:=> [:cat TxOrTime] Db])

(defn query-as-of
  [tx-or-time q & inputs]
  (if (seq inputs)
    (apply d/q q (as-of-db tx-or-time) inputs)
    (d/q q (as-of-db tx-or-time))))

(m/=> query-as-of [:=> [:cat TxOrTime Query [:* :any]] :any])

(defn query-since
  [tx-or-time q & inputs]
  (if (seq inputs)
    (apply d/q q (since-db tx-or-time) inputs)
    (d/q q (since-db tx-or-time))))

(m/=> query-since [:=> [:cat TxOrTime Query [:* :any]] :any])

(defn query-history
  [q & inputs]
  (if (seq inputs)
    (apply d/q q (history-db) inputs)
    (d/q q (history-db))))

(m/=> query-history [:=> [:cat Query [:* :any]] :any])

;; =============================================================================
;; ActionCommit <-> entity serialization
;;
;; The content-addressed snapshot blob store (dedup) lives in `store.blobs`;
;; this layer just dehydrates on write and rehydrates on read, injecting
;; `query` into the read path.
;; =============================================================================

(defn- commit->entity*
  "Internal: build the datahike entity given a PRE-DEHYDRATED refs map.
   Splitting this out lets `append-commit!` share one `snapshot->refs+blobs`
   computation with the entity build. `:commit/merge-parent-id` mirrors
   `:commit/parent-id`: nil (ordinary commit) serializes as the empty-string
   sentinel. `:commit/verification-edn` is the pr-str of the behaviour verdict
   (CARTO-RBT-B0b). `:commit/certificate-edn` carries the transition proof
   witness; an omitted witness is persisted as explicit unknown, never as the
   proven identity. Source/target WorldRefs and the patch digest are optional
   compatibility columns: empty strings denote legacy unbound transitions.
   `:commit/reproject-scope` is the empty-string sentinel when no carto
   re-projection is owed (CARTO-RBT-A4). `:commit/post-images-edn` is the
   pr-str of the apply's post-image hashes, the empty string when unknown."
  [c refs]
  {:commit/id                 (:commit/id c)
   :commit/parent-id          (or (:commit/parent-id c) "")
   :commit/merge-parent-id    (or (:commit/merge-parent-id c) "")
   :commit/timestamp          (or (:commit/timestamp c) (java.util.Date.))
   :commit/applied?           (boolean (:commit/applied? c))
   :commit/reverted?          (boolean (:commit/reverted? c))
   :commit/action-edn         (pr-str (:commit/action c))
   :commit/patch-edn          (pr-str (:commit/patch c))
   :commit/inverse-edn        (pr-str (:commit/inverse c))
   :commit/inverse-action-edn (pr-str (:commit/inverse-action c))
   :commit/conformal-edn      (pr-str (:commit/conformal-delta c))
   :commit/verification-edn   (pr-str (:commit/verification c))
   :commit/certificate-edn    (pr-str (or (:commit/certificate c)
                                          cert/unknown-certificate))
   :commit/source-world-edn   (if-some [source (:commit/source-world c)]
                                (pr-str source)
                                "")
   :commit/target-world-edn   (if-some [target (:commit/target-world c)]
                                (pr-str target)
                                "")
   :commit/patch-digest       (or (:commit/patch-digest c) "")
   :commit/reproject-scope    (or (:commit/reproject-scope c) "")
   :commit/post-images-edn    (if-some [post (:commit/post-images c)]
                                (pr-str post)
                                "")
   :commit/snapshot-edn       (pr-str refs)})

(defn commit->entity
  "Project an ActionCommit map to a datahike entity. The snapshot is
   dehydrated to `{path -> {:blob/hash h}|::absent}`; blob bodies travel
   separately via `append-commit!`. nil patches/actions serialize as
   \"nil\"; nil parent-id becomes the empty-string root sentinel."
  [c]
  (commit->entity* c (:refs (blobs/snapshot->refs+blobs (:commit/snapshot c)))))

(def CommitEntity
  "The datahike entity a commit serializes to: id, sentinel-encoded parents,
   and every EDN column as a string."
  [:map
   [:commit/id CommitId]
   [:commit/parent-id :string]
   [:commit/merge-parent-id :string]
   [:commit/timestamp inst?]
   [:commit/applied? :boolean]
   [:commit/reverted? :boolean]
   [:commit/action-edn :string]
   [:commit/patch-edn :string]
   [:commit/inverse-edn :string]
   [:commit/inverse-action-edn :string]
   [:commit/conformal-edn :string]
   [:commit/verification-edn :string]
   [:commit/certificate-edn :string]
   [:commit/source-world-edn :string]
   [:commit/target-world-edn :string]
   [:commit/patch-digest :string]
   [:commit/reproject-scope :string]
   [:commit/post-images-edn :string]
   [:commit/snapshot-edn :string]])

(m/=> commit->entity [:=> [:cat [:map [:commit/id CommitId]]] CommitEntity])

(declare read-blob-file)

(defn entity->commit
  "Reconstruct an ActionCommit map from a pulled datahike entity. The
   empty-string parent sentinel maps back to nil; snapshot refs are
   rehydrated via the blob store (legacy raw-string contents pass
   through). `:commit/merge-parent-id` decodes like `:commit/parent-id` —
   the empty-string sentinel AND a missing attr (pre-norm-004 commits) both
   collapse to nil. `:commit/verification` decodes from its EDN column; a
   missing attr (pre-norm-006 commits) collapses to nil. A missing or nil
   `:commit/certificate-edn` (pre-norm-008) becomes the explicit bottom
   `cert/unknown-certificate`; it must never decode as the proven identity.
   Missing/empty transition binding columns (pre-norm-009) decode to nil so
   path construction can classify them as explicit legacy-unbound evidence.
   `:commit/reproject-scope` decodes like the parent sentinel — empty string
   AND a missing attr (pre-norm-007 commits) both collapse to nil
   (CARTO-RBT-A4). `:commit/post-images` decodes the same way: empty or
   missing (pre-norm-010) is nil, meaning the post-images are unknown."
  [e]
  (when (:commit/id e)
    (let [p    (:commit/parent-id e)
          mp   (:commit/merge-parent-id e)
          rs   (:commit/reproject-scope e)
          sw   (:commit/source-world-edn e)
          tw   (:commit/target-world-edn e)
          pd   (:commit/patch-digest e)
          pi   (:commit/post-images-edn e)
          refs (edn/read-string (:commit/snapshot-edn e))]
      {:commit/id              (:commit/id e)
       :commit/parent-id       (when (and p (not= "" p)) p)
       :commit/merge-parent-id (when (and mp (not= "" mp)) mp)
       :commit/timestamp       (:commit/timestamp e)
       :commit/applied?        (:commit/applied? e)
       :commit/reverted?       (:commit/reverted? e)
       :commit/action          (edn/read-string (:commit/action-edn e))
       :commit/patch           (edn/read-string (:commit/patch-edn e))
       :commit/inverse         (edn/read-string (:commit/inverse-edn e))
       :commit/inverse-action  (when-let [s (:commit/inverse-action-edn e)]
                                 (edn/read-string s))
       :commit/conformal-delta (edn/read-string (:commit/conformal-edn e))
       :commit/verification    (when-let [s (:commit/verification-edn e)]
                                 (edn/read-string s))
       :commit/certificate     (or (when-let [s (:commit/certificate-edn e)]
                                     (edn/read-string s))
                                   cert/unknown-certificate)
       :commit/source-world    (when (and sw (not= "" sw))
                                 (edn/read-string sw))
       :commit/target-world    (when (and tw (not= "" tw))
                                 (edn/read-string tw))
       :commit/patch-digest    (when (and pd (not= "" pd)) pd)
       :commit/reproject-scope (when (and rs (not= "" rs)) rs)
       :commit/post-images     (when (and pi (not= "" pi))
                                 (edn/read-string pi))
       :commit/snapshot        (blobs/refs->snapshot query read-blob-file refs)})))

(m/=> entity->commit [:=> [:cat [:maybe :map]] [:maybe Commit]])

;; =============================================================================
;; ActionLog API
;; =============================================================================

(defn- blob-root
  "The blob directory of the open store when it is a FILE store, else nil
   (an in-memory store keeps bodies inline)."
  []
  (let [cfg (resolve-config)]
    (when (= :file (get-in cfg [:store :backend]))
      (blob-files/blobs-root (get-in cfg [:store :path])))))

(defn- read-blob-file
  "Body of `hash` from the open store's blob files, or nil. A corrupt or
   unreadable file makes only that snapshot entry unavailable (nil, so the
   `{:blob/hash h}` ref stays in its place) with a WARN; the rest of
   `load-log` loads."
  [hash]
  (when-let [root (blob-root)]
    (let [res (blob-files/read-blob root hash)]
      (if (r/ok? res)
        (:ok res)
        (log/warn "action-log blob unreadable; that commit's snapshot entry is unavailable"
                  {:hash hash :error (:message res)})))))

(defn- head-move-tx
  "tx-data that moves HEAD from `expected` to `commit-id`: a compare-and-swap
   once a \"HEAD\" ref exists, so a writer in ANOTHER process that moved HEAD
   meanwhile fails the whole transaction; a plain upsert before (a fresh or
   pre-A1 log)."
  [expected commit-id]
  (if (refs/ref-exists? query refs/head-ref-name)
    [[:db/cas [:ref/name refs/head-ref-name] :ref/commit-id
      (or expected "") (or commit-id "")]]
    [{:ref/name refs/head-ref-name :ref/commit-id (or commit-id "")}]))

(defn undoable?
  "True when `commit` carries something an undo could use: a semantic
   inverse Action, an inverse patch, or a non-empty pre-edit snapshot."
  [commit]
  (boolean (or (:commit/inverse-action commit)
               (:commit/inverse commit)
               (seq (:commit/snapshot commit)))))

(m/=> undoable? [:=> [:cat :map] :boolean])

(defn skipped?
  "True when an `append-commit!` answer is the hard-cap skip: nothing was
   stored and HEAD did not move."
  [result]
  (= :action-log/skipped-hard-cap (:error result)))

(m/=> skipped? [:=> [:cat :any] :boolean])

(defn- persist-commit!
  "Write `commit`'s blob files, then its blob rows, entity and the HEAD move
   `advance-head` in ONE transaction. -> `commit`.

   Measured for CWF-3 (2026-12-17): re-sending the rows of blobs the log
   already stores adds no datom (the :blob/hash upsert resolves to the stored
   entity), and filtering them with a hash lookup first made the transact
   slower, not faster. The rows stay; the end-of-pass writes are what were
   batched (`settled-outcome/settle!`)."
  [commit advance-head]
  (let [{:keys [refs blobs]} (blobs/snapshot->refs+blobs (:commit/snapshot commit))
        root  (blob-root)
        rows  (if root
                (mapv (fn [{:blob/keys [hash content] :as b}]
                        (blob-files/write-blob! root hash content)
                        (dissoc b :blob/content))
                      blobs)
                (vec blobs))
        head  (when advance-head (apply head-move-tx advance-head))]
    (transact! (-> rows (conj (commit->entity* commit refs)) (into head)))
    commit))

(defn- skip-commit!
  "Log the hard-cap skip of `commit`. -> the skip Err, carrying no commit id
   a caller could put on its undo stack."
  [commit]
  (log/warn "action-log store above its hard cap: not persisting a commit that cannot be undone"
            {:commit-id (:commit/id commit) :size @size-state})
  (r/err :action-log/skipped-hard-cap {:skipped true}))

(defn append-commit!
  "Persist one ActionCommit in ONE datahike transaction: the blob rows, the
   commit entity and, with `:advance-head [expected commit-id]`, the HEAD
   move (CAS). One transaction per commit, not one per step: every
   transaction path-copies the index (incident 20261125132658-7db58723).

   On a FILE store the blob bodies are written first as content-addressed
   gzip files beside the store (`store.blob-files`), and the datoms carry only
   hash and byte count, so a commit never names a body that is not on disk.
   An in-memory store keeps bodies inline as `:blob/content`.

   While the newest size check finds the store above its hard cap
   (`degraded?`), a commit nothing could undo (`undoable?`) is NOT persisted
   and HEAD does not move (`hard-cap-decision`).
   -> the stored commit, or the Err `{:error :action-log/skipped-hard-cap
      :skipped true}` (`skipped?`), which names no commit id: a caller must
      not record it as HEAD nor push it on an undo stack."
  ([commit] (append-commit! commit nil))
  ([commit {:keys [advance-head]}]
   (case (hard-cap-decision (degraded?) (undoable? commit))
     :skip    (skip-commit! commit)
     :persist (persist-commit! commit advance-head))))

(m/=> append-commit! [:function
                      [:=> [:cat [:map [:commit/id CommitId]]]
                       [:or [:map [:commit/id CommitId]]
                        [:map [:error [:= :action-log/skipped-hard-cap]] [:skipped [:= true]]]]]
                      [:=> [:cat [:map [:commit/id CommitId]] [:maybe :map]]
                       [:or [:map [:commit/id CommitId]]
                        [:map [:error [:= :action-log/skipped-hard-cap]] [:skipped [:= true]]]]]])

(defn- commit-stored?
  "True when the store holds a commit entity with `commit-id`."
  [commit-id]
  (some? (query '[:find ?e . :in $ ?id :where [?e :commit/id ?id]] commit-id)))

(defn clear-reproject-scope!
  "Reset commit `commit-id`'s :commit/reproject-scope to the empty-string
   sentinel — the post-commit carto re-projection it owed is done. Idempotent;
   returns commit-id.

   Writes only to a STORED commit. An upsert by :commit/id (unique/identity)
   on an id the store does not hold mints a ghost commit entity with no
   history, which `load-log` then counts: a post-write pass that outlived its
   store (a test's reset, a swapped db path) must clear nothing."
  [commit-id]
  (when (commit-stored? commit-id)
    (transact! [{:commit/id commit-id :commit/reproject-scope ""}]))
  commit-id)

(m/=> clear-reproject-scope! [:=> [:cat CommitId] CommitId])

(defn commits-owing-reprojection
  "Every persisted commit whose carto re-projection is still owed — its
   :commit/reproject-scope is non-empty (a crash-orphan if it survived a
   process boundary). Returns [{:commit/id id :commit/reproject-scope scope} ...]."
  []
  (->> (query '[:find ?id ?scope
                :where [?c :commit/reproject-scope ?scope]
                       [(not= ?scope "")]
                       [?c :commit/id ?id]])
       (mapv (fn [[id scope]] {:commit/id id :commit/reproject-scope scope}))))

(defn owed-graph-files
  "Files still owed by journaled commits. Read only an already-open journal;
   keys of the snapshot refs suffice, so no archived source blobs are read."
  []
  (when-let [conn @conn-atom]
    (into []
          (mapcat (fn [[scope ^java.util.Date timestamp refs]]
                    (for [file (keys (edn/read-string refs))]
                      {:file file :scope scope :since (.getTime timestamp)
                       :reason "journaled graph projection pending"})))
          (d/q '[:find ?scope ?timestamp ?refs
                 :where [?c :commit/reproject-scope ?scope]
                        [(not= ?scope "")]
                        [?c :commit/timestamp ?timestamp]
                        [?c :commit/snapshot-edn ?refs]]
               (d/db conn)))))

(m/=> commits-owing-reprojection
  [:=> [:cat] [:vector [:map [:commit/id CommitId] [:commit/reproject-scope [:string {:min 1}]]]]])

(m/=> owed-graph-files
  [:=> [:cat] [:maybe [:vector [:map [:file :string] [:scope :string] [:since :int] [:reason :string]]]]])

(defn mark-reverted!
  "Set `:commit/reverted?` on a STORED commit. An id the store does not hold
   is left alone: the upsert would mint a ghost commit entity."
  [commit-id reverted?]
  (when (commit-stored? commit-id)
    (transact! [{:commit/id commit-id :commit/reverted? (boolean reverted?)}]))
  nil)

(m/=> mark-reverted! [:=> [:cat CommitId :any] :nil])

(defn load-commit
  "Load one ActionCommit by id, or nil."
  [commit-id]
  (entity->commit
   (query '[:find (pull ?e [*]) .
            :in $ ?id
            :where [?e :commit/id ?id]]
          commit-id)))

(m/=> load-commit [:=> [:cat [:maybe CommitId]] [:maybe Commit]])

(defn load-log
  "Load every ActionCommit, ordered by timestamp (oldest first)."
  []
  (->> (query '[:find [(pull ?e [*]) ...]
                :where [?e :commit/id]])
       (keep entity->commit)
       (sort-by :commit/timestamp)
       vec))

(m/=> load-log [:=> [:cat] [:vector Commit]])

;; =============================================================================
;; Refs — HEAD is the named ref "HEAD" (CARTO-RBT-A1)
;;
;; Named-ref CRUD is dependency-inverted into `store.refs`; this layer injects
;; `transact!`/`query` and keeps the legacy `:log/head` read-fallback so
;; pre-A1 on-disk databases keep resolving HEAD until the first `set-head!`
;; writes the "HEAD" ref.
;; =============================================================================

(defn set-ref!
  "Point ref `ref-name` at `commit-id` (nil/empty ⇒ unborn). Idempotent."
  [ref-name commit-id]
  (refs/set-ref! transact! ref-name commit-id))

(m/=> set-ref! [:=> [:cat :string [:maybe CommitId]] :nil])

(defn ref-commit-id
  "Commit id ref `ref-name` points at, or nil when absent/unborn."
  [ref-name]
  (refs/ref-commit-id query ref-name))

(m/=> ref-commit-id [:=> [:cat :string] [:maybe CommitId]])

(defn ref-exists?
  "True iff a named ref `ref-name` exists (born OR unborn)."
  [ref-name]
  (refs/ref-exists? query ref-name))

(m/=> ref-exists? [:=> [:cat :string] :boolean])

(defn list-refs
  "Map of {ref-name -> commit-id|nil} for every named ref."
  []
  (refs/list-refs query))

(m/=> list-refs [:=> [:cat] [:map-of :string [:maybe CommitId]]])

(defn delete-ref!
  "Retract ref `ref-name` entirely."
  [ref-name]
  (refs/delete-ref! transact! ref-name))

(m/=> delete-ref! [:=> [:cat :string] :nil])

(defn- legacy-head-commit-id
  "Read the pre-A1 `:log/head` singleton head-pointer. Fallback for on-disk
   DBs written before named refs existed — used only until the first
   `set-head!` writes the \"HEAD\" ref."
  []
  (let [cid (query '[:find ?cid .
                     :where [?h :log/head ?k] [?h :log/head-commit-id ?cid]])]
    (when (and cid (not= "" cid)) cid)))

(defn set-head!
  "Point HEAD at `commit-id` (nil/empty ⇒ empty log). HEAD is the ref named
   `refs/head-ref-name`; this is a thin wrapper over `set-ref!`."
  [commit-id]
  (set-ref! refs/head-ref-name commit-id))

(m/=> set-head! [:=> [:cat [:maybe CommitId]] :nil])

(defonce ^:private history-lock (java.util.concurrent.locks.ReentrantLock. true))

(defn with-history-lock*
  "Call `f` holding the ActionLog history lock: the one lock every
   read-HEAD, append, move-HEAD sequence in this JVM runs under, so two agents
   committing (or one committing while another undoes) cannot both read the
   same HEAD and fork the log with one commit silently orphaned. Reentrant."
  [f]
  (.lock ^java.util.concurrent.locks.ReentrantLock history-lock)
  (try (f)
       (finally (.unlock ^java.util.concurrent.locks.ReentrantLock history-lock))))

(m/=> with-history-lock* [:=> [:cat ifn?] :any])

(defmacro with-history-lock
  "Evaluate `body` holding the ActionLog history lock (`with-history-lock*`)."
  [& body]
  `(with-history-lock* (fn [] ~@body)))

(defn reverted-tx
  "tx-data setting `:commit/reverted?` on each STORED commit of `commit-ids`
   (an id the store does not hold is skipped: the upsert would mint a ghost
   commit entity)."
  [reverted? commit-ids]
  (into [] (comp (filter commit-stored?)
                 (map (fn [id] {:commit/id id :commit/reverted? (boolean reverted?)})))
        commit-ids))

(m/=> reverted-tx [:=> [:cat :any [:sequential [:maybe CommitId]]] [:vector :map]])

(defn advance-head!
  "Move HEAD from `expected` to `commit-id` as a compare-and-swap in the store,
   so a writer in ANOTHER process that moved HEAD meanwhile makes this throw
   instead of being overwritten. Before any \"HEAD\" ref exists (a fresh or
   pre-A1 log) it is a plain upsert. nil/empty ids mean the empty log.

   `extra-tx` (e.g. `reverted-tx`) rides in the SAME transaction, so an undo
   or redo that flips a commit's reverted flag and moves HEAD writes once."
  ([expected commit-id] (advance-head! expected commit-id nil))
  ([expected commit-id extra-tx]
   (transact! (into (vec extra-tx) (head-move-tx expected commit-id)))
   nil))

(m/=> advance-head! [:function
                     [:=> [:cat [:maybe CommitId] [:maybe CommitId]] :nil]
                     [:=> [:cat [:maybe CommitId] [:maybe CommitId] [:maybe [:sequential :any]]] :nil]])

(defn head-commit
  "Load the current HEAD ActionCommit, or nil when the log is empty. The named
   ref \"HEAD\" is authoritative when its entity exists (born OR unborn); only
   when no \"HEAD\" ref has ever been written does this fall back to the legacy
   `:log/head` singleton (pre-A1 on-disk DBs)."
  []
  (let [hid (if (refs/ref-exists? query refs/head-ref-name)
              (ref-commit-id refs/head-ref-name)
              (legacy-head-commit-id))]
    (when hid (load-commit hid))))

(m/=> head-commit [:=> [:cat] [:maybe Commit]])

;; =============================================================================
;; Dedup metrics — observability for the content-addressed blob store
;; =============================================================================

(defn dedup-metrics
  "Snapshot dedup statistics for the live action-log store.

     :blobs/total         distinct content blobs currently stored
     :blobs/total-bytes   sum of :blob/byte-count over those blobs
     :refs/total          total non-absent content references across every
                          commit snapshot (the no-dedup row count)
     :refs/total-bytes    naive bytes if every reference materialized its
                          own copy (what storage would cost without dedup)
     :dedup-ratio         refs/blobs (1.0 = no sharing; higher = better)
     :bytes-saved         refs/total-bytes − blobs/total-bytes

   Refs are counted by walking loaded commits and inspecting their
   hydrated snapshot values, so legacy raw-string snapshots ARE counted
   in the naive byte total — making the ratio honest across the
   mixed-format window."
  []
  (let [blob-rows  (query '[:find ?h ?n
                            :where [?b :blob/hash ?h] [?b :blob/byte-count ?n]])
        blobs-total (count blob-rows)
        blobs-bytes (long (reduce + 0 (map second blob-rows)))
        commits     (load-log)
        strings     (into [] (comp (mapcat (comp vals :commit/snapshot))
                                   (filter string?))
                          commits)
        refs-total  (count strings)
        refs-bytes  (long (reduce + 0
                                  (map (fn [^String s]
                                         (alength (.getBytes s "UTF-8")))
                                       strings)))]
    {:blobs/total       blobs-total
     :blobs/total-bytes blobs-bytes
     :refs/total        refs-total
     :refs/total-bytes  refs-bytes
     :dedup-ratio       (if (pos? blobs-total)
                          (double (/ refs-total blobs-total))
                          1.0)
     :bytes-saved       (- refs-bytes blobs-bytes)}))

(m/=> dedup-metrics
  [:=> [:cat]
   [:map
    [:blobs/total [:int {:min 0}]]
    [:blobs/total-bytes :int]
    [:refs/total [:int {:min 0}]]
    [:refs/total-bytes :int]
    [:dedup-ratio :double]
    [:bytes-saved :int]]])
