;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.speculate
  "U2.1 Speculative Branch Execution — try N candidate refactor branches in
   isolation, score each via probes, pick the winner, optionally commit it
   atomically. The 'killer move' for ling decision-making: instead of
   committing one guess and discovering breakage post-hoc, evaluate
   competing CartoPatch candidates against the live filesystem with
   forced rollback, then act on evidence.

   Pipeline per branch:

     snapshot affected files
       → execute-op! each leaf op (using patch-apply primitives)
       → run probes on the mutated state
       → ALWAYS rollback (winner or loser — only the final selection
         actually persists)
       → record evaluation

   After every branch is scored, the engine optionally re-applies the
   winning patch through `patch-apply/apply-patch!` (which itself does
   snapshot + verify + rollback-on-fault), so the chosen branch lands
   under the same atomic guarantees as a regular U1.1 refactor-tx.

   Composition with sister U-series:
     U1.1 Refactor Tx     — atomic apply of a single composite patch
     U1.2 Multi-Datalog   — read-side parallel queries
     U1.3 Edit-Script DSL — declarative match-rewrite
     U2.1 Speculate       — read+write trial; pick best of N alternatives

   Probes (built-in registry; extensible via `register-probe!`):

     :probe/syntax-ok      Re-parse touched files; 1.0 = parses, 0.0 = fails
     :probe/files-changed  Count of files actually mutated (lower = surgical)
     :probe/lines-delta    Total |line-count delta| across files (lower = smaller blast radius)
     :probe/byte-delta     Total |byte delta| across files
     :probe/kg-iso         verify-isomorphism on touched files; 1.0 = clean,
                           0.0 = isomorphism faults
     :probe/op-count       Number of leaf ops applied (lower = simpler)

   Probe contract — `(probe-fn ctx) -> {:score number :ok? bool [:detail any]}`
     ctx = {:branch-id  str
            :ops        [op ...]      flat patch ops just applied
            :files      [path ...]    affected files
            :pre        {path content} snapshot taken before apply
            :post       {path content} files-on-disk after apply
            :scope      str           project-id
            :execute-results [...]    per-op execute-op! results}

   Scoring: weighted sum of probe scores. Default weights = 1.0. Higher is
   better. A branch with any probe `:ok? false` is marked `:disqualified?
   true` and never wins, regardless of score, unless `:allow-failures?`
   is set in opts.

   Returns:
     {:evaluations [{:branch-id :label :probes {pid {...}} :total-score
                     :ok? :disqualified? :ops-applied :files-affected}]
      :winner-id  str-or-nil
      :winner     branch-spec-or-nil
      :applied?   bool   ;; true iff caller asked + winner committed
      :apply-result {...} ;; only when :applied? true}"
  (:require [clojure.string :as str]
            [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.cartography.handlers.common :refer [try-resolve]]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.artisan.action-algebra.pipeline :as pipeline]
            [hive-carto.structural :as structural]
            [hive-carto.carto-editing.file-guard :as fg]))

;; =============================================================================
;; Patch-tree helpers — duplicated from patch-apply on purpose: those are
;; ns-private there for SLAP reasons, and we want zero compile-time
;; coupling to private vars. Wire-format identity guaranteed by trifecta.
;; =============================================================================

(defn- flatten-patch
  "Recursively flatten a CartoPatch into a flat vec of leaf ops."
  [p]
  (adt-case patch/CartoPatch p
    :patch/concat         (vec (mapcat flatten-patch (:patches p)))
    :patch/empty          []
    :patch/delete-form    [p]
    :patch/insert-form    [p]
    :patch/replace-form   [p]
    :patch/add-require    [p]
    :patch/remove-require [p]
    :patch/remove-import  [p]
    :patch/create-file    [p]
    :patch/edn-assoc-in   [p]
    :patch/edn-dissoc-in  [p]
    :patch/alias-def      [p]
    :patch/insert-declare [p]))

(defn- op->files
  "Affected file paths for a single leaf op. May contain nils when a
   qn cannot be resolved without scope context — caller filters."
  [op resolve-qn]
  (adt-case patch/CartoPatch op
    :patch/delete-form    [(resolve-qn (:qn op))]
    :patch/insert-form    [(:file op)]
    :patch/replace-form   [(or (:file op) (resolve-qn (:qn op)))]
    :patch/add-require    [(:file op)]
    :patch/remove-require [(:file op)]
    :patch/remove-import  [(:file op)]
    :patch/edn-assoc-in   [(:file op)]
    :patch/edn-dissoc-in  [(:file op)]
    :patch/create-file    [(:file op)]
    :patch/alias-def      [(:file op)]
    :patch/insert-declare [(:file op)]
    :patch/concat         []
    :patch/empty          []))

(defn- collect-files
  "Distinct affected files across all leaf ops. Best-effort qn-resolution
   via the `hive-carto.structural` seam; unresolvable qns drop out (their
   files come back into scope at execute-op! time and snapshot picks
   them up via fallback-resolve)."
  [flat-ops scope]
  (let [proj-dir   (when scope (structural/guess-project-dir scope))
        resolve-qn (fn [qn]
                     (when (and qn proj-dir)
                       (let [[ns-part _] (structural/parse-qn qn)]
                         (when ns-part
                           (structural/resolve-ns-to-file ns-part proj-dir)))))]
    (->> flat-ops
         (mapcat #(op->files % resolve-qn))
         (filter (every-pred string? seq))
         distinct
         vec)))

;; =============================================================================
;; Probe registry
;; =============================================================================

(defonce ^:private probe-registry (atom {}))

(defn register-probe!
  "Register a custom probe under `id` (a kw). `probe-fn` receives a ctx
   map (see ns-doc) and must return {:score number :ok? bool [:detail any]}.
   Idempotent. Returns the id."
  [id probe-fn]
  (when-not (keyword? id)
    (throw (ex-info "probe id must be a keyword" {:id id})))
  (when-not (ports/invokable? probe-fn)
    (throw (ex-info "probe-fn must be a function" {:id id})))
  (swap! probe-registry assoc id probe-fn)
  id)

(defn probe-ids
  "Return the set of registered probe ids (built-in + custom)."
  []
  (set (keys @probe-registry)))

(defn- resolve-probe
  "Look up a probe by id. Returns the fn or nil."
  [id]
  (get @probe-registry id))

;; =============================================================================
;; Built-in probes
;; =============================================================================

(defn- syntax-ok-probe
  "Re-parse every touched file via the `hive-carto.structural` form parser.
   Pass iff every file parses cleanly. Score = ratio parsed/total."
  [{:keys [files post]}]
  (let [results
        (for [f files
              :let [content (get post f)]
              :when (and content (not= content ::patch-apply/absent))]
          (let [res (r/rescue ::parse-failed (structural/file-outline content))]
            {:file f :ok? (not= res ::parse-failed)}))
        total (count results)
        ok    (count (filter :ok? results))]
    (if (zero? total)
      {:score 1.0 :ok? true :detail :no-files}
      {:score   (double (/ ok total))
       :ok?     (= ok total)
       :detail  (vec (remove :ok? results))})))

(defn- files-changed-probe
  "Count files whose content differs from the snapshot. Lower is better;
   we map count → score with an exponential decay so 0 changes = 1.0,
   1 change = ~0.61, 2 = ~0.37, etc. Always :ok? true (informational)."
  [{:keys [pre post files]}]
  (let [changed (count
                 (for [f files
                       :let [a (get pre f)
                             b (get post f)]
                       :when (not= a b)]
                   f))]
    {:score   (Math/exp (- (double changed)))
     :ok?     true
     :detail  {:changed changed :total (count files)}}))

(defn- count-lines [^String s]
  (if (str/blank? s) 0 (count (str/split-lines s))))

(defn- lines-delta-probe
  "Sum of |delta-lines| across files. score = 1/(1+delta). Always :ok?."
  [{:keys [pre post files]}]
  (let [delta (transduce
               (map (fn [f]
                      (let [a (get pre f)
                            b (get post f)
                            la (if (string? a) (count-lines a) 0)
                            lb (if (string? b) (count-lines b) 0)]
                        (Math/abs (- lb la)))))
               +
               0
               files)]
    {:score   (/ 1.0 (inc (double delta)))
     :ok?     true
     :detail  {:delta delta}}))

(defn- byte-delta-probe
  [{:keys [pre post files]}]
  (let [delta (transduce
               (map (fn [f]
                      (let [a (get pre f)
                            b (get post f)
                            la (if (string? a) (count a) 0)
                            lb (if (string? b) (count b) 0)]
                        (Math/abs (- lb la)))))
               +
               0
               files)]
    {:score   (/ 1.0 (inc (Math/log (inc (double delta)))))
     :ok?     true
     :detail  {:delta delta}}))

(defn- op-count-probe
  [{:keys [ops]}]
  (let [n (count ops)]
    {:score   (/ 1.0 (inc (double n)))
     :ok?     true
     :detail  {:ops n}}))

(defn- kg-iso-probe
  "Probe via verify-isomorphism on the touched files. 1.0 + ok? when
   verify returns r/ok; 0.0 + not-ok? when it reports faults; skip
   gracefully (1.0 ok? :detail :unverifiable) when the verify ns is
   not on the classpath or no scope was supplied."
  [{:keys [scope files ops]}]
  (let [verify-fn (try-resolve
                   'hive-carto.carto-editing.queries/verify-isomorphism)]
    (cond
      (not scope)
      {:score 1.0 :ok? true :detail :no-scope}

      (not verify-fn)
      {:score 1.0 :ok? true :detail :verify-unresolved}

      :else
      (let [anchor-qns (into #{}
                             (keep (fn [op]
                                     (adt-case patch/CartoPatch op
                                       :patch/delete-form  (:qn op)
                                       :patch/replace-form (:qn op)
                                       :patch/alias-def    (:target-qn op)
                                       :patch/insert-form    nil
                                       :patch/add-require    nil
                                       :patch/remove-require nil
                                       :patch/remove-import  nil
                                       :patch/edn-assoc-in   nil
                                       :patch/edn-dissoc-in  nil
                                       :patch/create-file    nil
                                       :patch/insert-declare nil
                                       :patch/concat         nil
                                       :patch/empty          nil)))
                             ops)
            v-res (r/try-effect* :verify-failed
                    (verify-fn (cond-> {:scope scope
                                        :changed-files (vec files)}
                                 (seq anchor-qns)
                                 (assoc :anchor-qns anchor-qns))))]
        (cond
          (r/err? v-res)
          {:score 0.0 :ok? false :detail v-res}

          (and (r/ok? v-res) (r/err? (:ok v-res)))
          {:score 0.0 :ok? false :detail (:ok v-res)}

          :else
          {:score 1.0 :ok? true :detail :clean})))))

(defn- preserve-return-shape-probe
  "Compare supplied before/after public return key sets."
  [{:keys [return-shape-before return-shape-after return-shape]}]
  (let [before (or return-shape-before (:before return-shape))
        after  (or return-shape-after (:after return-shape))]
    (if (and before after)
      (let [shape (pipeline/preserve-return-shape before after)]
        {:score  (if (:ok? shape) 1.0 0.0)
         :ok?    (:ok? shape)
         :detail shape})
      {:score 1.0 :ok? true :detail :no-return-shape})))

(register-probe! :probe/preserve-return-shape preserve-return-shape-probe)

(defn- behavior-iso-probe
  "Probe via `verify-behavior` (pre-snapshotted mode). `eval-branch!`
   captures pre-bindings BEFORE op apply and threads them into ctx —
   the probe runs AFTER apply, comparing pre/post outputs sample-by-sample.

   1.0 + :ok? when every sample agrees under the comparator (or epsilon).
   0.0 + :ok? false on divergence.
   Skips gracefully (1.0 :ok? :detail :no-samples) when samples-by-qn is
   absent / verify-behavior is not on the classpath."
  [{:keys [pre-bindings samples-by-qn epsilon skip-qns]}]
  (let [verify-fn (try-resolve
                   'hive-carto.carto-editing.behavior-iso/verify-behavior)]
    (cond
      (or (empty? samples-by-qn) (empty? pre-bindings))
      {:score 1.0 :ok? true :detail :no-samples}

      (not verify-fn)
      {:score 1.0 :ok? true :detail :verify-unresolved}

      :else
      (let [v-res (r/try-effect* :behavior-failed
                    (verify-fn (cond-> {:anchor-qns    (set (keys pre-bindings))
                                        :samples-by-qn samples-by-qn
                                        :pre-bindings  pre-bindings}
                                 epsilon  (assoc :epsilon epsilon)
                                 skip-qns (assoc :skip-qns skip-qns))))]
        (cond
          (r/err? v-res)
          {:score 0.0 :ok? false :detail v-res}

          (and (r/ok? v-res) (r/err? (:ok v-res)))
          {:score 0.0 :ok? false :detail (:ok v-res)}

          :else
          {:score 1.0 :ok? true :detail :equivalent})))))

;; Register built-ins eagerly at ns-load time so callers can use them
;; without bootstrapping. Idempotent — re-loading the ns is safe.
(register-probe! :probe/syntax-ok     syntax-ok-probe)
(register-probe! :probe/files-changed files-changed-probe)
(register-probe! :probe/lines-delta   lines-delta-probe)
(register-probe! :probe/byte-delta    byte-delta-probe)
(register-probe! :probe/op-count      op-count-probe)
(register-probe! :probe/kg-iso        kg-iso-probe)

;; =============================================================================
;; Branch-spec validation
;; =============================================================================

(register-probe! :probe/behavior-iso  behavior-iso-probe)

(defn- valid-branch?
  "A branch spec is a map with :id (string) and :patch (CartoPatch ADT
   value). Optional :label (string)."
  [b]
  (and (map? b)
       (string? (:id b))
       (seq (:id b))
       (map? (:patch b))
       (contains? (:patch b) :adt/variant)))

(defn- coerce-branches
  "Normalize input branches: every entry must be a {:id :patch [:label]}
   map. Returns {:ok [...] } or {:err msg}."
  [branches]
  (cond
    (nil? branches)
    {:err "branches required (non-empty seq of {:id :patch} maps)"}

    (not (sequential? branches))
    {:err (str "branches must be sequential; got " (type branches))}

    (empty? branches)
    {:err "branches is empty"}

    :else
    (let [bad (remove valid-branch? branches)]
      (cond
        (seq bad)
        {:err (str "invalid branch spec(s): " (count bad)
                   " — each entry needs :id (str) and :patch (CartoPatch)")}

        (not= (count branches) (count (distinct (map :id branches))))
        {:err "branch :id values must be unique"}

        :else
        {:ok (vec branches)}))))

;; =============================================================================
;; Single-branch evaluation
;; =============================================================================

(defn- read-current-state
  "Slurp every file (or mark ::patch-apply/absent if missing). Used to
   capture both pre- and post-apply state for probe ctx."
  [files]
  (reduce (fn [acc f]
            (assoc acc f
                   (if (.exists (java.io.File. ^String f))
                     (slurp f)
                     ::patch-apply/absent)))
          {}
          files))

(defn- run-probes
  "Sequentially run each probe-id against ctx. Probe failures (thrown
   exceptions) collapse into {:score 0.0 :ok? false :detail ex-data}.
   Returns {probe-id {:score :ok? :detail}}."
  [probe-ids ctx]
  (reduce (fn [acc pid]
            (let [pfn (resolve-probe pid)]
              (if-not pfn
                (assoc acc pid {:score 0.0 :ok? false
                                :detail :probe-unregistered})
                (let [res (r/rescue
                           {:score 0.0 :ok? false :detail :probe-threw}
                           (pfn ctx))]
                  (assoc acc pid res)))))
          {}
          probe-ids))

(defn- score-branch
  "Aggregate probe results into a single weighted total. Disqualified
   when any probe is `:ok? false` and `:allow-failures?` is not set."
  [probe-results weights allow-failures?]
  (let [total (reduce-kv
               (fn [acc pid {:keys [score]}]
                 (+ acc (* (double (get weights pid 1.0))
                           (double (or score 0.0)))))
               0.0
               probe-results)
        any-fail? (some (comp false? :ok?) (vals probe-results))
        disqualified? (and (not allow-failures?) (boolean any-fail?))]
    {:total-score total
     :ok?         (not any-fail?)
     :disqualified? disqualified?}))

(defn- eval-branch-locked!
  "Evaluate a single branch in isolation. Runs with the branch's files locked
   and writes journaled into `journal`; the restore is conditional on it."
  [{:keys [id label patch]}
   {:keys [scope probes weights allow-failures?
           samples-by-qn epsilon skip-qns
           return-shape return-shape-before return-shape-after]}
   journal]
  (let [flat      (flatten-patch patch)
        files     (collect-files flat scope)
        snapshot  (patch-apply/snapshot-files! files)
        snap-bind (try-resolve
                   'hive-carto.carto-editing.behavior-iso/snapshot-bindings)
        pre-bindings (when (and snap-bind (seq samples-by-qn))
                       (snap-bind (vec (keys samples-by-qn))))
        apply-results
        (loop [remaining flat
               idx       0
               acc       []
               aborted?  false]
          (if (or aborted? (empty? remaining))
            acc
            (let [op  (first remaining)
                  res (r/try-effect* :op-exception
                        (patch-apply/execute-op! op scope))
                  outcome
                  (cond
                    (r/err? res)       {:idx idx :ok? false :err res}
                    (r/err? (:ok res)) {:idx idx :ok? false :err (:ok res)}
                    :else              {:idx idx :ok? true
                                        :ok-data (:ok (:ok res))})]
              (recur (rest remaining) (inc idx)
                     (conj acc outcome)
                     (not (:ok? outcome))))))
        apply-ok?  (every? :ok? apply-results)
        post-state (read-current-state files)
        ctx        {:branch-id id
                    :ops       flat
                    :files     files
                    :pre       snapshot
                    :post      post-state
                    :scope     scope
                    :execute-results apply-results
                    :pre-bindings pre-bindings
                    :samples-by-qn samples-by-qn
                    :epsilon epsilon
                    :skip-qns skip-qns
                    :return-shape return-shape
                    :return-shape-before return-shape-before
                    :return-shape-after return-shape-after}
        probe-res  (run-probes (or probes []) ctx)
        scored     (score-branch probe-res
                                 (or weights {})
                                 (boolean allow-failures?))
        rollback-ok? (patch-apply/rollback! snapshot @journal)]
    (log/debug "speculate: branch" id
               "apply-ok?" apply-ok?
               "score" (:total-score scored)
               "disq?" (:disqualified? scored)
               "rollback-ok?" rollback-ok?)
    {:branch-id     id
     :label         label
     :ops-applied   (count (filter :ok? apply-results))
     :ops-total     (count flat)
     :apply-ok?     apply-ok?
     :files-affected (vec files)
     :probes        probe-res
     :total-score   (:total-score scored)
     :ok?           (and apply-ok? (:ok? scored))
     :disqualified? (or (not apply-ok?) (:disqualified? scored))
     :rollback-ok?  rollback-ok?}))

(defn- eval-branch!
  "Evaluate a single branch in isolation. The branch temporarily rewrites the
   live files, so they stay locked (`file-guard/with-file-locks`) from apply
   through probes to restore; no other carto edit can land on them and be
   erased by the restore. A lock timeout disqualifies the branch unapplied."
  [{:keys [id label patch] :as branch} {:keys [scope] :as opts}]
  (let [files (collect-files (flatten-patch patch) scope)]
    (try
      (fg/with-file-locks files
        (let [journal (fg/new-journal)]
          (fg/with-guarded-writes journal
            (eval-branch-locked! branch opts journal))))
      (catch clojure.lang.ExceptionInfo e
        (if (fg/locked-error? e)
          {:branch-id      id
           :label          label
           :ops-applied    0
           :ops-total      (count (flatten-patch patch))
           :apply-ok?      false
           :files-affected (vec files)
           :probes         []
           :total-score    0
           :ok?            false
           :disqualified?  true
           :rollback-ok?   true
           :error          (ex-message e)}
          (throw e))))))

;; =============================================================================
;; Winner selection
;; =============================================================================

(defn- pick-winner
  "Highest total-score among non-disqualified evaluations. Ties broken
   by branch-id stability. Returns the eval map or nil."
  [evaluations]
  (->> evaluations
       (remove :disqualified?)
       (sort-by (juxt (comp - :total-score) :branch-id))
       first))

;; =============================================================================
;; Public API
;; =============================================================================

(defn speculate!
  "Run speculative evaluation across `branches`. See ns-doc for shape."
  [branches {:keys [probes weights allow-failures? scope select apply?
                    samples-by-qn epsilon skip-qns
                    return-shape return-shape-before return-shape-after]}]
  (let [coerced (coerce-branches branches)]
    (if (:err coerced)
      (r/err :bad-branches {:detail (:err coerced)})
      (let [bs        (:ok coerced)
            probe-ids (or (seq probes)
                          [:probe/syntax-ok
                           :probe/kg-iso
                           :probe/files-changed
                           :probe/lines-delta])
            eval-opts {:scope scope
                       :probes probe-ids
                       :weights (or weights {})
                       :allow-failures? (boolean allow-failures?)
                       :samples-by-qn samples-by-qn
                       :epsilon epsilon
                       :skip-qns skip-qns
                       :return-shape return-shape
                       :return-shape-before return-shape-before
                       :return-shape-after return-shape-after}
            evaluations (mapv #(eval-branch! % eval-opts) bs)
            winner-eval (pick-winner evaluations)
            winner-bid  (:branch-id winner-eval)
            winner-spec (some #(when (= (:id %) winner-bid) %) bs)
            base {:evaluations evaluations
                  :winner-id   winner-bid
                  :winner      winner-spec
                  :probes      (vec probe-ids)
                  :select      (or select :all)}]
        (cond
          (and apply? winner-spec)
          (let [apply-res (patch-apply/apply-patch! (:patch winner-spec)
                                                    {:scope scope})]
            (r/ok (assoc base
                         :applied?     (r/ok? apply-res)
                         :apply-result apply-res)))

          apply?
          (r/ok (assoc base
                       :applied? false
                       :apply-result {:error :no-winner}))

          :else
          (r/ok (assoc base :applied? false)))))))