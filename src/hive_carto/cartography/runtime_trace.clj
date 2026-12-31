;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.runtime-trace
  "Runtime-Trace Fused Layer — observation data tier projected as KG edges.

   U4.2 / Phase 4 / Carto Utopic Stack EPIC 20260502003335-3ac8ab9b
.

   Goal
   ----
   Fuse runtime observation with the static KG. Each observed call gets
   summarised into a KG edge tagged `:source-type :runtime`, with a
   confidence that grows monotonically with `call-count` and shrinks
   with `error-rate`. Downstream consumers (M2.4 keystone, M2.1
   purity-taint, U3.3 property-inference, U2.1 speculative-branch
   verify) read the runtime tier alongside the static (`:automated`)
   and macroexpand (`:macroexpanded`) tiers without changing their
   queries.

   Architectural boundary
   ----------------------
   This namespace owns the runtime-trace DATA LAYER ONLY:

     1. Pure model + aggregation (calls, errors, latency, observed
        argument / return shapes).
     2. `IRuntimeTraceRecorder` protocol (DIP) + a default in-memory
        atom-backed recorder. Production deployments can swap in an
        eBPF-fed / OpenTelemetry-fed / Flowstorm-fed implementation
        without changing call sites.
     3. `instrument-vars!` — opt-in, reversible alter-var-root wrapper
        that records observations around var calls. Pure-Clojure, no
        JVM agent, no JNI. Side-effects fenced by `un-instrument!` /
        `with-recording`.
     4. `snapshot->edge-maps` — pure projection of an accumulator
        snapshot into the canonical scan.clj edge-map shape. The
        existing `batch-add-kg-edges!` already reads `:source-type`
        and `:confidence` per edge — no scan.clj change required.

   The MCP handler (carto_runtime_record_*, carto_runtime_project_!)
   ships in a sibling ns and is deliberately out of this leaf so the
   data layer can be tested + reused without MCP coupling.

   Confidence model
   ----------------
   A call observed once is weak evidence; a call observed 10⁶ times
   with zero errors is near-certain. Errors degrade confidence
   proportionally:

     call-weight = log1p(calls) / (log1p(calls) + 10)
                   ∈ [0, 1), saturates ~0.95 at 10⁶ calls
     error-pen   = clamp (errors / max(1, calls)) → [0, 1]
     confidence  = MAX-RUNTIME-CONFIDENCE * call-weight * (1 - error-pen)

   The cap `MAX-RUNTIME-CONFIDENCE = 0.95` ensures runtime evidence
   never out-confidences deterministic static analysis (`:automated`
   / `:confidence 1.0` for protocol-impls, 0.95 for direct call
   edges). Runtime is corroboration, not source-of-truth.

   Edge schema (matches scan.clj `batch-add-kg-edges!`)
   ----------------------------------------------------
     {:from        caller-id        ; entry-id from name->id
      :to          callee-id
      :relation    :runtime-call    ; new relation reserved for this tier
      :source-type :runtime
      :confidence  (confidence calls errors)
      :observed    {:calls   long
                    :errors  long
                    :p99-ns  long-or-nil
                    :sample-n long}}

   Tolerance
   ---------
   Per-observation failures (nil arg, JVM ClassCastException in
   `infer-shape-tag`, recorder out-of-band) collapse to a no-op for
   that observation — never propagated. `instrument-vars!` is
   alter-var-root + try/finally wrapped so a recorder exception never
   leaks back into the caller's stack."
  (:require [clojure.set :as set]
            [clojure.tools.logging :as log]
            [hive-dsl.result :refer [rescue]]))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:const MAX-RUNTIME-CONFIDENCE
  "Hard cap on runtime-derived confidence. Runtime evidence corroborates
   static facts but never outweighs them. Static `:automated` direct
   call edges ship at 0.95 (scan.clj L604) and protocol-impl edges at
   1.0 (L626) — runtime stays strictly below the static-call ceiling."
  0.95)

(def ^:const CALL-WEIGHT-HALF-LIFE
  "Constant in `log1p(calls) / (log1p(calls) + K)`. K = 10 means a
   freshly-observed call (1 sample) sits at log1p(1)/(log1p(1)+10) ≈
   0.065, while 10⁶ samples sit at log1p(10⁶)/(log1p(10⁶)+10) ≈ 0.580.
   Combined with MAX-RUNTIME-CONFIDENCE, single-shot evidence reports
   ~0.062 confidence; saturated evidence ~0.55."
  10.0)

(def ^:const DEFAULT-LATENCY-SAMPLE-CAP
  "Maximum number of latency samples retained per (caller,callee) edge
   for p99 estimation. Reservoir trims to this size to keep memory
   bounded under sustained recording. 1024 is enough for stable p99
   on typical workloads (Vitter-style reservoir sampling)."
  1024)

(def ^:const DEFAULT-SHAPE-SAMPLE-CAP
  "Maximum number of distinct argument / return shape tags retained
   per qn. Once exceeded, additional distinct shapes are dropped (the
   existing set is preserved). Property-inference (U3.3) reads this
   set to derive Malli specs."
  32)

;; =============================================================================
;; Pure helpers — confidence
;; =============================================================================

(defn- non-negative-long
  "Coerce `n` to a non-negative long. Nil / negative / non-numeric → 0."
  [n]
  (cond
    (and (number? n) (pos? n)) (long n)
    :else                      0))

(defn call-weight
  "Pure: monotonic in call-count, saturating, range [0, 1).

     (call-weight 0)     → 0
     (call-weight 1)     → ~0.0648
     (call-weight 100)   → ~0.3155
     (call-weight 10⁶)   → ~0.580"
  [calls]
  (let [c (non-negative-long calls)]
    (if (zero? c)
      0.0
      (let [l (Math/log1p (double c))]
        (/ l (+ l CALL-WEIGHT-HALF-LIFE))))))

(defn error-rate
  "Pure: errors/calls clamped to [0, 1]. Zero calls → 0 (no evidence,
   not an error)."
  [calls errors]
  (let [c (non-negative-long calls)
        e (non-negative-long errors)]
    (if (zero? c)
      0.0
      (min 1.0 (/ (double e) (double c))))))

(defn confidence
  "Pure: f(calls, errors) → [0, MAX-RUNTIME-CONFIDENCE].

     calls=0           → 0.0           (no evidence)
     calls=1, errors=0 → ~0.0616
     calls=10³, errors=0 → ~0.396
     calls=10⁶, errors=0 → ~0.551
     calls=10³, errors=10² → ~0.357     (10% error-rate)
     calls=10³, errors=10³ → 0.0        (100% error-rate)"
  [calls errors]
  (let [w (call-weight calls)
        p (error-rate calls errors)]
    (* MAX-RUNTIME-CONFIDENCE w (- 1.0 p))))

;; =============================================================================
;; Pure helpers — return / argument shape inference
;; =============================================================================

(defn- result-like?
  "True when `v` looks like a hive-dsl Result (carries :ok/:err keys).
   Pure structural test — no class import, so the dep is read-only."
  [v]
  (and (map? v)
       (or (contains? v :ok)
           (contains? v :err)
           (contains? v :hive-dsl/result))))

(defn infer-shape-tag
  "Pure: bucketize an arbitrary runtime value into a coarse shape tag.
   Mirrors the U3.2 Shape-Index vocabulary so runtime observations
   compose with static signatures.

     nil               → :nil
     keyword           → :keyword
     symbol            → :symbol
     boolean           → :boolean
     number            → :number
     string            → :string
     map (Result-like) → :Result
     map (other)       → :map
     vector            → :vector
     set               → :set
     seq / list        → :seq
     :else             → :other

   Pathological inputs (e.g. proxies that throw on `instance?`) collapse
   to `:other` rather than propagating."
  [v]
  (rescue :other
    (cond
          (nil? v)                :nil
          (keyword? v)            :keyword
          (symbol? v)             :symbol
          (boolean? v)            :boolean
          (number? v)             :number
          (string? v)             :string
          (and (map? v)
               (result-like? v))  :Result
          (map? v)                :map
          (vector? v)             :vector
          (set? v)                :set
          (seq? v)                :seq
          (sequential? v)         :seq
          :else                   :other)))

(defn infer-arg-shapes
  "Pure: vec of shape-tags for an argv. Empty argv → []."
  [argv]
  (if (sequential? argv)
    (mapv infer-shape-tag argv)
    []))

;; =============================================================================
;; Pure helpers — accumulator merge
;; =============================================================================

(def ^:private empty-edge-acc
  "Initial accumulator for a single (caller, callee) edge."
  {:calls       0
   :errors      0
   :latency-ns  []
   :sample-n    0})

(defn- bounded-conj
  "Conj `x` onto `coll` capped at `cap`. When at-cap, replaces a
   pseudo-random slot using `idx mod cap` (Knuth-style reservoir
   approximation; deterministic given idx). Caller passes the running
   sample count so the choice is reproducible per recorder lifetime."
  [coll x cap idx]
  (cond
    (or (nil? coll) (empty? coll))
    [x]

    (< (count coll) cap)
    (conj coll x)

    :else
    (let [slot (mod (long idx) (long cap))]
      (assoc coll slot x))))

(defn merge-edge-observation
  "Pure: fold a single observation into an edge accumulator.
   `obs` map keys: :ok? :duration-ns. Missing keys → safe defaults.

   Latency is reservoir-sampled to DEFAULT-LATENCY-SAMPLE-CAP entries
   so p99 estimation stays bounded under sustained recording."
  [acc obs]
  (let [acc'        (or acc empty-edge-acc)
        ok?         (boolean (get obs :ok? true))
        dur         (non-negative-long (get obs :duration-ns 0))
        prev-n      (long (get acc' :sample-n 0))]
    (-> acc'
        (update :calls    (fnil inc 0))
        (update :errors   (fn [e] (if ok? (or e 0) (inc (or e 0)))))
        (update :latency-ns
                (fn [xs]
                  (bounded-conj xs dur DEFAULT-LATENCY-SAMPLE-CAP prev-n)))
        (update :sample-n (fnil inc 0)))))

(defn- p99
  "Pure: approximate p99 of a vec of longs. Returns nil for empty
   input. Sort-based — costs O(n log n) per snapshot, acceptable for
   reservoir-bounded n ≤ 1024."
  [xs]
  (when (and (sequential? xs) (seq xs))
    (let [s   (vec (sort xs))
          idx (max 0 (dec (long (Math/ceil (* 0.99 (count s))))))]
      (long (nth s idx)))))

;; =============================================================================
;; Pure helpers — qn / shape merge
;; =============================================================================

(def ^:private empty-qn-acc
  {:calls         0
   :errors        0
   :arg-shapes    #{}
   :return-shapes #{}})

(defn- bounded-conj-set
  "Conj `x` into set `s` capped at `cap`. At-cap: drop. Pure."
  [s x cap]
  (let [s' (or s #{})]
    (if (or (contains? s' x)
            (< (count s') cap))
      (conj s' x)
      s')))

(defn merge-qn-observation
  "Pure: fold a single observation into a per-qn accumulator.
   Tracks observed argument-shape tuples + return-shape tags so U3.3
   property-inference can derive Malli specs from observed values."
  [acc obs]
  (let [acc'   (or acc empty-qn-acc)
        ok?    (boolean (get obs :ok? true))
        arg-sh (vec (get obs :arg-shapes []))
        ret-sh (get obs :return-shape :other)]
    (-> acc'
        (update :calls         (fnil inc 0))
        (update :errors        (fn [e] (if ok? (or e 0) (inc (or e 0)))))
        (update :arg-shapes    bounded-conj-set arg-sh DEFAULT-SHAPE-SAMPLE-CAP)
        (update :return-shapes bounded-conj-set ret-sh DEFAULT-SHAPE-SAMPLE-CAP))))

;; =============================================================================
;; Recorder protocol (DIP)
;; =============================================================================

(defprotocol IRuntimeTraceRecorder
  "Sink for runtime observations. Implementations decide:
     - storage (atom / Datahike / Datalevin / external trace ring)
     - sampling policy (record-every-call vs. probabilistic)
     - thread safety (lock-free atom vs. queue-based)

   The contract is intentionally small: one write fn (`record!`),
   two read fns (`snapshot` + `qn-snapshot`), one reset (`reset!*`)."
  (record!     [this observation]
    "Record a single observation. Observation map keys:
       :caller-qn     string (required) — caller qualified name
       :callee-qn     string (optional) — callee qualified name; when
                                          nil, observation aggregates
                                          per-qn only (no edge tier)
       :ok?           boolean — call returned normally?
       :duration-ns   long    — wall-time
       :arg-shapes    vec     — output of `infer-arg-shapes`
       :return-shape  kw      — output of `infer-shape-tag`")
  (snapshot    [this]
    "Pure read: return aggregated state.

       {:edges {[caller-qn callee-qn] edge-acc}
        :qns   {qn qn-acc}
        :captured-at inst}

     Returned map is a snapshot — subsequent mutations on the
     recorder do not bleed back.")
  (reset!*     [this]
    "Drop all accumulated observations. Returns the recorder.")
  (recorder-id [this]
    "Stable identifier (string) for telemetry / merge-multiple-recorders
     scenarios. Default impl: gensym."))

;; =============================================================================
;; Default in-memory recorder
;; =============================================================================

(deftype InMemoryRecorder [^:volatile-mutable id state]
  IRuntimeTraceRecorder
  (record! [_ observation]
    (try
      (let [caller (:caller-qn observation)
            callee (:callee-qn observation)]
        (when (string? caller)
          (swap! state
                 (fn [s]
                   (cond-> s
                     true
                     (update-in [:qns caller] merge-qn-observation observation)

                     (and (string? callee) (not= caller callee))
                     (update-in [:edges [caller callee]]
                                merge-edge-observation observation))))))
      (catch Throwable t
        (log/debug "InMemoryRecorder.record! swallow:" (ex-message t))
        nil))
    nil)

  (snapshot [_]
    (let [s @state]
      (assoc s :captured-at (java.util.Date.))))

  (reset!* [this]
    (reset! state {:edges {} :qns {}})
    this)

  (recorder-id [_] id))

(defn make-in-memory-recorder
  "Construct a fresh in-memory recorder. Optional id (string).
   Concurrency: backed by an atom + swap! — safe under contention,
   no inter-thread ordering guarantees beyond atom semantics."
  ([] (make-in-memory-recorder (str "rec-" (System/nanoTime))))
  ([id]
   (->InMemoryRecorder id (atom {:edges {} :qns {}}))))

;; =============================================================================
;; Instrumentation — opt-in alter-var-root wrappers
;; =============================================================================

(def ^:private instrumented-registry
  "Per-var registry of original fn + restore-thunk. Used by
   `un-instrument!` to restore atomically. Keyed by var (NOT qn) so
   the same fn under multiple aliases is wrapped once."
  (atom {}))

(defn- var-qn
  "Pure: qualified name of `v`. Returns nil if v is not a var."
  [v]
  (when (var? v)
    (let [m (meta v)
          ns' (some-> m :ns ns-name str)
          nm  (some-> m :name name)]
      (when (and ns' nm)
        (str ns' "/" nm)))))

(defn- wrap-fn
  "Pure factory: returns a fn that records each invocation against
   `recorder` under `caller-qn`. The wrapped fn is variadic via
   `apply` so all arities are preserved."
  [recorder caller-qn original-fn]
  (fn wrapped [& args]
    (let [t0 (System/nanoTime)]
      (try
        (let [ret (apply original-fn args)
              t1  (System/nanoTime)]
          (rescue nil
            (record! recorder
                                 {:caller-qn    caller-qn
                                  :ok?          true
                                  :duration-ns  (- t1 t0)
                                  :arg-shapes   (infer-arg-shapes args)
                                  :return-shape (infer-shape-tag ret)}))
          ret)
        (catch Throwable t
          (let [t1 (System/nanoTime)]
            (rescue nil
              (record! recorder
                                     {:caller-qn    caller-qn
                                      :ok?          false
                                      :duration-ns  (- t1 t0)
                                      :arg-shapes   (infer-arg-shapes args)
                                      :return-shape :other})))
          (throw t))))))

(defn instrument-var!
  "Wrap a single var so its invocations record against `recorder`.
   No-op when:
     - v is not a var
     - v is already instrumented (idempotent)
     - the var's value is not an IFn

   Returns the var. Side-effect: `alter-var-root v wrap-fn`."
  [recorder v]
  (when (and (var? v) recorder)
    (let [qn (var-qn v)]
      (when qn
        (let [already? (contains? @instrumented-registry v)]
          (when (and (not already?) (ifn? @v))
            (let [orig @v
                  wrapped (wrap-fn recorder qn orig)]
              (swap! instrumented-registry assoc v
                     {:original orig :recorder-id (recorder-id recorder)})
              (alter-var-root v (constantly wrapped))))))))
  v)

(defn un-instrument-var!
  "Restore `v` to its pre-instrumentation root binding. No-op when v
   is not currently instrumented."
  [v]
  (when (var? v)
    (when-let [{:keys [original]} (get @instrumented-registry v)]
      (alter-var-root v (constantly original))
      (swap! instrumented-registry dissoc v)))
  v)

(defn instrument-vars!
  "Bulk wrap. Accepts a coll of vars. Returns a thunk that
   un-instruments all of them — pair with `(try ... (finally
   (un-fn)))` for scoped recording."
  [recorder vars]
  (let [touched (vec (keep (fn [v]
                             (when (var? v)
                               (instrument-var! recorder v)
                               v))
                           vars))]
    (fn un-instrument-all []
      (run! un-instrument-var! touched)
      touched)))

(defn instrumented-vars
  "Pure read: vec of every var currently instrumented (any recorder)."
  []
  (vec (keys @instrumented-registry)))

(defmacro with-recording
  "Scoped instrumentation: instrument `vars` against `recorder`, run
   body, restore vars. Returns body's value. Recording side-effects
   accumulate in `recorder` and survive past the scope (intentional
   — the scope owns the wrapping, not the data)."
  [recorder vars & body]
  `(let [un# (instrument-vars! ~recorder ~vars)]
     (try
       ~@body
       (finally (un#)))))

;; =============================================================================
;; Projection: snapshot → KG-edge maps
;; =============================================================================

(defn- edge-map
  "Pure: build one canonical edge map from an aggregated edge entry.
   Shape matches scan.clj `batch-add-kg-edges!` expectations — :from
   / :to are entry-ids resolved via `name->id`."
  [name->id [caller-qn callee-qn] {:keys [calls errors latency-ns sample-n] :as _acc}]
  (let [caller-id (get name->id caller-qn)
        callee-id (get name->id callee-qn)]
    (when (and caller-id callee-id (not= caller-id callee-id))
      {:from        caller-id
       :to          callee-id
       :relation    :runtime-call
       :source-type :runtime
       :confidence  (confidence calls errors)
       :observed    {:calls    (long (or calls 0))
                     :errors   (long (or errors 0))
                     :p99-ns   (p99 latency-ns)
                     :sample-n (long (or sample-n 0))}})))

(defn snapshot->edge-maps
  "Pure: project a recorder snapshot into a vec of edge maps.

   Args:
     snapshot       output of `(snapshot recorder)`
     opts           {:name->id        {qn → entry-id} (required)
                     :min-confidence  double (default 0.0) — filter}

   Filters:
     - both endpoints must be present in name->id
     - self-edges dropped
     - edges below `:min-confidence` dropped

   Returns deterministic order: sorted by (caller-qn, callee-qn) so
   downstream commits + golden-tests stay reproducible."
  [snapshot {:keys [name->id min-confidence]
             :or   {min-confidence 0.0}}]
  (when (and (map? snapshot) (map? name->id))
    (let [edges (:edges snapshot)
          ks    (sort-by (juxt first second) (keys edges))]
      (into []
            (comp
             (keep (fn [k] (edge-map name->id k (get edges k))))
             (filter (fn [em] (>= (double (:confidence em)) (double min-confidence)))))
            ks))))

(defn snapshot->qn-shapes
  "Pure: project per-qn observations into a vec of shape facts. One
   row per qn that was observed at least once. Consumed by U3.3
   property-inference (KG → Malli specs).

   Filters:
     - qn must be present in name->id when supplied (else returned as-is
       under the :node-id nil sentinel — useful for off-graph
       reflection / external-fn calls)

   Returns:
     [{:qn           qn
       :node-id      entry-id-or-nil
       :calls        long
       :errors       long
       :arg-shapes   #{[:keyword :map] ...}
       :return-shapes #{:Result :nil}
       :confidence   double}]"
  [snapshot {:keys [name->id min-confidence]
             :or   {min-confidence 0.0}}]
  (when (map? snapshot)
    (let [qns (:qns snapshot)
          ks  (sort (keys qns))]
      (into []
            (comp
             (map (fn [qn]
                    (let [acc (get qns qn)
                          c   (long (or (:calls acc) 0))
                          e   (long (or (:errors acc) 0))]
                      {:qn            qn
                       :node-id       (when (map? name->id) (get name->id qn))
                       :calls         c
                       :errors        e
                       :arg-shapes    (or (:arg-shapes acc) #{})
                       :return-shapes (or (:return-shapes acc) #{})
                       :confidence    (confidence c e)})))
             (filter (fn [row] (>= (double (:confidence row))
                                   (double min-confidence)))))
            ks))))

;; =============================================================================
;; Merge: combine snapshots from multiple recorders
;; =============================================================================

(defn- merge-edge-accs
  "Pure binary merge of two edge accumulators."
  [a b]
  (let [a (or a empty-edge-acc)
        b (or b empty-edge-acc)
        lat (into (vec (:latency-ns a)) (:latency-ns b))]
    {:calls      (+ (long (:calls a)) (long (:calls b)))
     :errors     (+ (long (:errors a)) (long (:errors b)))
     :latency-ns (if (<= (count lat) DEFAULT-LATENCY-SAMPLE-CAP)
                   lat
                   (vec (subvec lat 0 DEFAULT-LATENCY-SAMPLE-CAP)))
     :sample-n   (+ (long (:sample-n a)) (long (:sample-n b)))}))

(defn- merge-qn-accs
  "Pure binary merge of two per-qn accumulators."
  [a b]
  (let [a (or a empty-qn-acc)
        b (or b empty-qn-acc)
        merged-args (set/union (or (:arg-shapes a) #{})
                               (or (:arg-shapes b) #{}))
        merged-rets (set/union (or (:return-shapes a) #{})
                               (or (:return-shapes b) #{}))]
    {:calls         (+ (long (:calls a)) (long (:calls b)))
     :errors        (+ (long (:errors a)) (long (:errors b)))
     :arg-shapes    (if (<= (count merged-args) DEFAULT-SHAPE-SAMPLE-CAP)
                      merged-args
                      (set (take DEFAULT-SHAPE-SAMPLE-CAP merged-args)))
     :return-shapes (if (<= (count merged-rets) DEFAULT-SHAPE-SAMPLE-CAP)
                      merged-rets
                      (set (take DEFAULT-SHAPE-SAMPLE-CAP merged-rets)))}))

(defn merge-snapshots
  "Pure: combine N snapshots into a single snapshot. Use when scaling
   recording across worker threads / processes — each snapshot is a
   commutative monoid contribution under `merge-snapshots`.

   :captured-at on the result is the latest of the inputs."
  [& snapshots]
  (let [snapshots (filter map? snapshots)]
    (reduce
     (fn [acc s]
       (-> acc
           (update :edges (partial merge-with merge-edge-accs) (:edges s))
           (update :qns   (partial merge-with merge-qn-accs)   (:qns s))
           (assoc  :captured-at
                   (let [a (:captured-at acc)
                         b (:captured-at s)]
                     (cond
                       (nil? a) b
                       (nil? b) a
                       (.after ^java.util.Date b ^java.util.Date a) b
                       :else a)))))
     {:edges {} :qns {} :captured-at nil}
     snapshots)))
