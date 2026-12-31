;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.behavior-iso
  "Behavioral isomorphism — extends `verify-isomorphism` with
   input/output equivalence checking across a refactor.

   `verify-isomorphism` proves that the call-graph topology survives
   a refactor; it cannot prove that semantics survive. A pure rewrite
   that swaps `+` for `-` preserves edges but not behavior. This ns
   closes that gap for **pure** functions:

     1. snapshot the var-bindings of anchor qns BEFORE the patch is
        applied (caller's responsibility — `snapshot-bindings`)
     2. apply the patch + reload changed namespaces
     3. snapshot post-bindings
     4. for each (qn, sample-input) pair: invoke pre-fn and post-fn,
        compare outputs

   Faults are surfaced via the closed `BehaviorFault` ADT so
   exhaustiveness checks ripple to consumers.

   Limitations (v0):
   - Pure-fn assumption: no IO/state capture. Impure fns produce
     spurious divergences and should be excluded by the caller via
     `:skip-qns`.
   - Caller-supplied samples only. Auto-generation via
     `clojure.spec.alpha/fdef` is a follow-up.
   - Strict `=` equality. NaN-safe + structural; floating-point
     epsilon comparison is a follow-up."
  (:require [hive-dsl.adt :refer [defadt]]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-spi.log.ports :as log]))

;; =============================================================================
;; BehaviorFault ADT
;; =============================================================================

(defadt BehaviorFault
  "Single behavioral defect found while comparing pre/post outputs of
   an anchor qn under a sample input. Closed sum — additions ripple via
   compile-time exhaustiveness."
  [:behavior/output-divergence {:qn string? :input vector?
                                :pre-output any? :post-output any?}]
  [:behavior/throws-divergence {:qn string? :input vector?
                                :pre-class any? :post-class any?}]
  [:behavior/arity-mismatch    {:qn string? :input vector? :reason any?}]
  [:behavior/unsamplable       {:qn string? :reason keyword?}])

;; =============================================================================
;; Pure helpers
;; =============================================================================

(defn- safe-eq?
  "Structural equality with NaN-safe semantics — NaN is equal to NaN.
   Falls back to clojure.core/= for everything else."
  [a b]
  (cond
    (and (number? a) (number? b)
         (Double/isNaN (double a)) (Double/isNaN (double b))) true
    :else (= a b)))

(defn- approx-eq?
  "Floating-point equality with epsilon tolerance. When both vals are
   numeric, compare via |a-b| ≤ epsilon. Recurses through sequentials
   and maps. NaN-safe (NaN ≈ NaN). Falls back to clojure.core/= for
   non-numeric leaves so non-fp paths don't get smudged by tolerance."
  [a b epsilon]
  (let [eps (double epsilon)]
    (cond
      (and (number? a) (number? b)
           (Double/isNaN (double a)) (Double/isNaN (double b))) true
      (and (number? a) (number? b))
      (<= (Math/abs (- (double a) (double b))) eps)
      (and (sequential? a) (sequential? b)
           (= (count a) (count b)))
      (every? true? (map #(approx-eq? %1 %2 eps) a b))
      (and (map? a) (map? b)
           (= (set (keys a)) (set (keys b))))
      (every? (fn [k] (approx-eq? (get a k) (get b k) eps)) (keys a))
      :else (= a b))))

(defn- pick-eq-fn
  "Pick comparator: epsilon-tolerant when a positive numeric :epsilon
   is supplied, otherwise the strict NaN-safe `safe-eq?`."
  [epsilon]
  (if (and epsilon (number? epsilon) (pos? (double epsilon)))
    (fn [a b] (approx-eq? a b epsilon))
    safe-eq?))

(defn- invoke
  "Invoke `f` with `args` (a vec). Returns `[:ok output]` on success,
   `[:throw ex-class]` on exception. Pure with respect to the caller —
   exception class is data."
  [f args]
  (try
    [:ok (apply f args)]
    (catch Throwable t
      [:throw (.getName (class t))])))

(defn- impure-via-meta?
  "Opt-in impurity marker. A var carrying `^:impure` or
   `^{:behavior-iso/skip true}` metadata is treated as impure and
   auto-skipped. Effectful (resolves the var) — caller MUST be on the
   effect boundary."
  [qn]
  (rescue false
          (let [v (requiring-resolve (symbol qn))
                m (some-> v meta)]
            (boolean (or (:impure m) (:behavior-iso/skip m))))))

(defn- partition-skipped
  "Effect boundary: split anchor-qns into [keep-qns skipped-qns] using
   explicit `skip-qns` (caller list) ∪ vars carrying `^:impure` /
   `^{:behavior-iso/skip true}` meta."
  [anchor-qns skip-qns]
  (let [explicit (set skip-qns)]
    (reduce
     (fn [[keep skipped] qn]
       (if (or (contains? explicit qn) (impure-via-meta? qn))
         [keep (conj skipped qn)]
         [(conj keep qn) skipped]))
     [[] []]
     anchor-qns)))

(defn- gen-samples-for-qn
  "Look up an fdef on `qn` (string) and generate `n` sample arglists
   via `clojure.spec.alpha/gen` + `clojure.spec.gen.alpha/sample`.
   Returns nil when no fdef is registered, the spec has no `:args`,
   or `test.check` is not on the classpath. Effect boundary —
   resolves vars at call time to keep behavior-iso usable when spec
   support is absent."
  [qn n]
  (try
    (let [s-get    (requiring-resolve 'clojure.spec.alpha/get-spec)
          s-gen    (requiring-resolve 'clojure.spec.alpha/gen)
          g-sample (requiring-resolve 'clojure.spec.gen.alpha/sample)
          fspec    (when s-get (s-get (symbol qn)))
          arg-spec (some-> fspec :args)
          gen-tree (when (and s-gen arg-spec) (s-gen arg-spec))]
      (when (and gen-tree g-sample)
        (vec (g-sample gen-tree (or n 10)))))
    (catch Throwable t
      (log/debug "gen-samples-for-qn: failed for" qn ":" (ex-message t))
      nil)))

(defn- auto-fill-samples
  "For each anchor qn lacking samples in `samples-by-qn`, try to
   generate `n` sample arglists via `gen-samples-for-qn`. qns whose
   spec gen returns nil are left absent — `classify-behavior-faults`
   will surface them as `:no-samples-supplied` (existing semantics).
   Effect boundary."
  [anchor-qns samples-by-qn n]
  (reduce (fn [acc qn]
            (if (seq (get acc qn))
              acc
              (if-let [s (gen-samples-for-qn qn n)]
                (assoc acc qn s)
                acc)))
          (or samples-by-qn {})
          anchor-qns))

(defn- compare-on-input
  "Pure: given a qn, its pre-fn / post-fn, an `eq?` comparator, and one
   sample-input vec, return nil (equivalent) or a BehaviorFault."
  [qn pre-fn post-fn eq? input]
  (let [[pre-tag pre-val]   (invoke pre-fn input)
        [post-tag post-val] (invoke post-fn input)]
    (cond
      (and (= :ok pre-tag) (= :ok post-tag))
      (when-not (eq? pre-val post-val)
        (behavior-fault :behavior/output-divergence
                        {:qn          qn
                         :input       (vec input)
                         :pre-output  pre-val
                         :post-output post-val}))

      (and (= :throw pre-tag) (= :throw post-tag))
      (when-not (= pre-val post-val)
        (behavior-fault :behavior/throws-divergence
                        {:qn          qn
                         :input       (vec input)
                         :pre-class   pre-val
                         :post-class  post-val}))

      :else
      (behavior-fault :behavior/throws-divergence
                      {:qn          qn
                       :input       (vec input)
                       :pre-class   (if (= :throw pre-tag) pre-val :ok)
                       :post-class  (if (= :throw post-tag) post-val :ok)}))))

(defn classify-behavior-faults
  "Pure: given pre-bindings / post-bindings (qn->fn) and samples-by-qn
   (qn->vec-of-arglists), return `{:divergences [...] :unsamplable [...]
   :arity-mismatches [...]}`. Each value is a vec of `BehaviorFault`.

   4-arity opts:
     :eq?          comparator (fn [a b] -> bool); defaults to safe-eq?.
                   Use pick-eq-fn to derive an epsilon-tolerant variant.
     :skipped-qns  collection of qns to bucket directly as
                   `:behavior/unsamplable` with `:reason :skipped` —
                   classify is pure, so the boundary determines
                   skip-eligibility upstream."
  ([pre-bindings post-bindings samples-by-qn]
   (classify-behavior-faults pre-bindings post-bindings samples-by-qn nil))
  ([pre-bindings post-bindings samples-by-qn opts]
   (let [{:keys [eq? skipped-qns]} opts
         eq-fn      (or eq? safe-eq?)
         skip-set   (set skipped-qns)
         skip-init  (reduce (fn [acc qn]
                              (update acc :unsamplable conj
                                      (behavior-fault :behavior/unsamplable
                                                      {:qn qn :reason :skipped})))
                            {:divergences      []
                             :arity-mismatches []
                             :unsamplable      []}
                            skip-set)
         active     (apply dissoc pre-bindings skip-set)]
     (reduce-kv
      (fn [acc qn pre-fn]
        (let [post-fn (get post-bindings qn)
              samples (get samples-by-qn qn)]
          (cond
            (or (nil? pre-fn) (nil? post-fn))
            (update acc :unsamplable conj
                    (behavior-fault :behavior/unsamplable
                                    {:qn qn :reason :var-not-resolvable}))

            (empty? samples)
            (update acc :unsamplable conj
                    (behavior-fault :behavior/unsamplable
                                    {:qn qn :reason :no-samples-supplied}))

            :else
            (reduce
             (fn [acc2 input]
               (if-let [fault (compare-on-input qn pre-fn post-fn eq-fn input)]
                 (let [variant (:adt/variant fault)
                       bucket  (case variant
                                 :behavior/output-divergence :divergences
                                 :behavior/throws-divergence :divergences
                                 :behavior/arity-mismatch    :arity-mismatches)]
                   (update acc2 bucket conj fault))
                 acc2))
             acc
             samples))))
      skip-init
      active))))

(defn behavior-fault->row
  "Strip the BehaviorFault ADT envelope for JSON serialization. Returns a
   plain map keyed by the data fields of the variant."
  [fault]
  (case (:adt/variant fault)
    :behavior/output-divergence {:qn (:qn fault)
                                 :input (:input fault)
                                 :pre-output (:pre-output fault)
                                 :post-output (:post-output fault)}
    :behavior/throws-divergence {:qn (:qn fault)
                                 :input (:input fault)
                                 :pre-class (:pre-class fault)
                                 :post-class (:post-class fault)}
    :behavior/arity-mismatch    {:qn (:qn fault)
                                 :input (:input fault)
                                 :reason (:reason fault)}
    :behavior/unsamplable       {:qn (:qn fault)
                                 :reason (:reason fault)}))

;; =============================================================================
;; Effect boundary — var resolution + reload
;; =============================================================================

(defn snapshot-bindings
  "Resolve each qn (a string `'ns/name'`) and dereference the var.
   Returns `{qn @var}`. Vars that fail to resolve are simply absent —
   `classify-behavior-faults` surfaces them as `:behavior/unsamplable`.

   This is the effect-boundary: callers MUST invoke before applying the
   patch to the source on disk."
  [qns]
  (reduce
   (fn [acc qn]
     (try
       (let [sym (symbol qn)
             v   (requiring-resolve sym)]
         (if v
           (assoc acc qn @v)
           acc))
       (catch Throwable t
         (log/debug "snapshot-bindings: failed for" qn ":" (ex-message t))
         acc)))
   {}
   qns))

(defn reload-changed-namespaces!
  "Re-require each ns owning a changed file, picking up new defns. Best-
   effort — failures logged + skipped (the rescan call itself happens
   elsewhere via verify-isomorphism).

   Public because pre-snapshotted callers (commit!, the A2 merge dry-run) must
   reload AFTER writing the patch so the behavioural leg observes POST behaviour
   — and, when they roll back, reload AGAIN to restore the live var image.

   Returns true when every file was read/reloaded successfully, false when any
   file failed. Existing callers may ignore this; rollback callers use it to
   avoid losing captured live-registry entries on a failed reload."
  [changed-files]
  (let [outcomes
        (mapv
         (fn [path]
           (try
             ;; Map file path -> ns symbol via slurp + first ns form. Cheap and
             ;; avoids requiring the carto KG (which may itself be reloading).
             (let [head (with-open [r (java.io.PushbackReader.
                                       (java.io.FileReader. ^String path))]
                          (read r))]
               (when (and (seq? head) (= 'ns (first head)))
                 (require (second head) :reload))
               true)
             (catch Throwable t
               (log/debug "reload-changed-namespaces!: failed for" path
                          ":" (ex-message t))
               false)))
         changed-files)]
    (every? true? outcomes)))

;; =============================================================================
;; Public API
;; =============================================================================

(defn verify-behavior
  "Behavioral counterpart to `verify-isomorphism` for pure fns.

   Two modes:

   1. Wrapped mode (preferred): caller supplies `:do-edit!` (0-arg fn that
      mutates source on disk) and `:samples-by-qn`. We snapshot pre,
      run do-edit!, reload nses, snapshot post, classify faults.

   2. Pre-snapshotted mode: caller already snapshotted via
      `snapshot-bindings` and applied the edit themselves. Pass
      `:pre-bindings` directly; we resolve post-bindings from current
      state and classify.

   Params:
     :anchor-qns       #{qn ...}                 — qns to verify (required)
     :samples-by-qn    {qn [[arg1 arg2 ...] ...]} — input samples
     :do-edit!         (fn [] ...)               — wrapped mode only
     :pre-bindings     {qn @var}                 — pre-snapshotted mode
     :changed-files    [path ...]                — for reload-namespaces (optional)
     :epsilon          pos number                — fp tolerance (optional;
                                                   default = strict =)
     :skip-qns         coll of qn                — explicit skip list;
                                                   vars with ^:impure or
                                                   ^{:behavior-iso/skip true}
                                                   meta are skipped too.
     :auto-gen?        bool                      — when true, anchor qns
                                                   missing :samples-by-qn
                                                   entries are filled via
                                                   clojure.spec.alpha/fdef
                                                   `:args` gen (B2). Falls
                                                   back to caller-supplied
                                                   samples when no fdef.
     :sample-count     int (default 10)          — N samples per auto-gen qn.

   Returns hive-dsl Result:

     (r/ok {:behavior-equivalent? true
            :forms-checked  N
            :samples-run    M})

     (r/err :behavior/divergent
            {:behavior-equivalent?  false
             :forms-checked         N
             :samples-run           M
             :divergences           [...]
             :arity-mismatches      [...]
             :unsamplable           [...]})"
  [{:keys [anchor-qns samples-by-qn do-edit! pre-bindings changed-files
           epsilon skip-qns auto-gen? sample-count]}]
  (let [qns                 (vec anchor-qns)
        [keep-qns skip-vec] (partition-skipped qns skip-qns)
        samples-by-qn*      (if auto-gen?
                              (auto-fill-samples keep-qns samples-by-qn
                                                 (or sample-count 10))
                              (or samples-by-qn {}))
        wrapped?            (some? do-edit!)
        pre-bindings*       (cond
                              (some? pre-bindings) pre-bindings
                              wrapped?             (snapshot-bindings keep-qns)
                              :else                {})]
    (when wrapped?
      (do-edit!)
      (reload-changed-namespaces! (or changed-files [])))
    (let [post-bindings (snapshot-bindings keep-qns)
          eq-fn         (pick-eq-fn epsilon)
          {:keys [divergences arity-mismatches unsamplable]}
          (classify-behavior-faults pre-bindings* post-bindings samples-by-qn*
                                    {:eq? eq-fn :skipped-qns skip-vec})
          samples-run   (reduce + 0 (map count (vals samples-by-qn*)))
          equivalent?   (and (empty? divergences)
                             (empty? arity-mismatches))
          base-stats    {:forms-checked (count qns)
                         :samples-run   samples-run}]
      (if equivalent?
        (r/ok (assoc base-stats
                     :behavior-equivalent? true
                     :unsamplable          (mapv behavior-fault->row unsamplable)))
        (r/err :behavior/divergent
               (assoc base-stats
                      :behavior-equivalent? false
                      :divergences          (mapv behavior-fault->row divergences)
                      :arity-mismatches     (mapv behavior-fault->row arity-mismatches)
                      :unsamplable          (mapv behavior-fault->row unsamplable)))))))

(def ^:private confirmed-iso-faults
  "Iso error categories that CONFIRM a structural fault. Only these short-circuit
   the behavioural leg. Every OTHER iso r/err is an abstention — the graph could
   not be compared — and an inability to compare is not evidence that behaviour
   survived, so the independent behavioural leg still runs."
  #{:iso/not-isomorphic :iso/pre-graph-unavailable})

(defn- iso-abstention
  "Stats recording that the structural leg could not decide, for merging into a
   combined ok. Carries :verify-inconclusive? so no downstream verdict can read
   the combined result as structurally clean."
  [iso-result]
  {:isomorphic?          :unverified
   :verify-inconclusive? true
   :iso-abstention       (:error iso-result)
   :iso-detail           (dissoc iso-result :error)})

(defn verify-iso-and-behavior
  "Orchestrator: run structural verify-isomorphism + behavioral
   verify-behavior in sequence. Returns a combined Result.

   Params: superset of both, including :allowed-new-edges for structural
   verification. Behavioral check is opt-in: provide :samples-by-qn or enable
   :auto-gen?, and pass :pre-bindings snapshotted before applying the patch.

   Returns:
     (r/ok {:isomorphic? true :behavior-equivalent? true ...})
     (r/err :iso/not-isomorphic {...}) on a confirmed structural fault
     (r/err :behavior/divergent {...}) on a behavioral fault.
   A structural abstention permits the behavioral check and is reported as
   :verify-inconclusive? on a combined success."
  [{:keys [anchor-qns samples-by-qn pre-bindings changed-files scope
           skip-rescan? auto-gen? sample-count skip-qns epsilon allowed-new-edges]}]
  (let [verify-iso (rescue nil
                           (requiring-resolve
                            'hive-carto.carto-editing.queries/verify-isomorphism))
        iso-result (when verify-iso
                     (verify-iso (cond-> {:anchor-qns    (or anchor-qns #{})
                                          :changed-files (or changed-files [])
                                          :scope         scope}
                                   skip-rescan? (assoc :skip-rescan? true)
                                   allowed-new-edges (assoc :allowed-new-edges allowed-new-edges))))]
    (cond
      (and iso-result (r/err? iso-result)
           (contains? confirmed-iso-faults (:error iso-result)))
      iso-result

      ;; Skip the behavioural leg only when there are no PRE bindings to compare
      ;; against, or when there is nothing to sample — i.e. no explicit samples
      ;; AND auto-gen is off. With `:auto-gen? true` the leg still runs on empty
      ;; explicit samples; verify-behavior fills them from fdef (B2).
      ;; With no behavioural evidence to add, an iso abstention stands as the
      ;; whole answer and is returned as the refusal it is.
      (or (empty? pre-bindings)
          (and (empty? samples-by-qn) (not auto-gen?)))
      (or iso-result
          (r/ok {:isomorphic?          true
                 :behavior-equivalent? :skipped
                 :forms-verified       (count (or anchor-qns #{}))
                 :edges-checked        0
                 :mode                 :iso-only}))

      :else
      (let [beh-result (verify-behavior
                        {:anchor-qns    anchor-qns
                         :samples-by-qn samples-by-qn
                         :pre-bindings  pre-bindings
                         :changed-files changed-files
                         :auto-gen?     auto-gen?
                         :sample-count  sample-count
                         :skip-qns      skip-qns
                         :epsilon       epsilon})
            abstained? (boolean (and iso-result (r/err? iso-result)))
            iso-stats  (if abstained? {} (or (:ok iso-result) {}))
            beh-stats  (when (r/ok? beh-result) (:ok beh-result))]
        (if (r/err? beh-result)
          beh-result
          (r/ok (cond-> (merge iso-stats beh-stats {:mode :iso+behavior})
                  abstained? (merge (iso-abstention iso-result)))))))))
