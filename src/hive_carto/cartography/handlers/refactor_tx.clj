;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.refactor-tx
  "Atomic multi-op edit handler — U1.1 of carto graph-native power-up.

   Single MCP entry point for transactional refactoring: compose multiple
   structural edits (write-form/insert-form/delete-form/create-file/
   add-require/remove-require/alias-def/insert-declare) into ONE atomic
   transaction with snapshot-based rollback + KG isomorphism verify.

   Lings previously called write-form / insert-form / delete-form
   sequentially. If op N failed, ops 0..N-1 were already on disk —
   partial-state corruption. This handler wraps them in a CartoPatch
   monoid and dispatches through `patch-apply/apply-patch!`, which does
   snapshot → execute → verify → rollback-on-failure as a unit.

   Sister U1.2 — read-side: `handle-multi-datalog` (named bag of queries).
   Sister U1.3 — declarative match-rewrite DSL."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.common :as common
             :refer [text-result error-result]]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-carto.cartography.handlers.foreign-tx :as foreign-tx]
            [hive-carto.cartography.handlers.text-tx :as text-tx]
            [hive-carto.carto-editing.leading-comments :as leading-comments]))

;; =============================================================================
;; Op-spec coercion
;; =============================================================================

(defn- coerce-op-kw
  "Normalize an :op input to a keyword. Accepts kw, string, or :foo string."
  [v]
  (cond
    (keyword? v) v
    (string? v)  (keyword (str/replace v #"^:" ""))
    :else        nil))

(defn- position-kw
  "Normalize a :position value to :after / :before / :replace, nil when absent,
   or ::invalid for anything else."
  [v]
  (cond
    (nil? v) nil
    (and (string? v) (str/blank? v)) nil
    :else (let [k (keyword (str/replace (name v) #"^:" ""))]
            (if (#{:after :before :replace} k) k ::invalid))))

(defn- positional-insert-spec
  "Rewrite an op-spec that asks for a POSITIONAL write into an :insert-form
   spec anchored on its qn. `:position \"after\"` on a write-form, or an
   :insert-form anchored by :qn + :position, used to fall through: write-form
   replaced the anchor and insert-form appended at EOF. Returns the spec
   unchanged when no positional rewrite applies, or {:err msg}."
  [{:keys [op] :as spec} idx]
  (let [op*  (coerce-op-kw op)
        pos  (position-kw (:position spec))
        qn   (or (patch/target-qn (patch/coerce-target spec)) (:qn spec))
        anch (when-not (str/blank? qn) qn)]
    (cond
      (= ::invalid pos)
      {:err (str "op #" idx ": :position must be \"after\", \"before\" or \"replace\"; got "
                 (pr-str (:position spec)))}

      (and (#{:write-form :replace-form} op*) (#{:after :before} pos))
      (if anch
        (-> spec
            (dissoc :qn :target :position :new-body)
            (assoc :op :insert-form
                   :body (or (:body spec) (:new-body spec))
                   pos anch))
        {:err (str "op #" idx ": :position " (name pos) " needs :qn naming the anchor form")})

      (and (= :insert-form op*) (= :replace pos))
      {:err (str "op #" idx ": :insert-form never replaces; use :write-form for :position replace")}

      (and (= :insert-form op*) anch (nil? (:after spec)) (nil? (:before spec)))
      (-> spec
          (dissoc :qn :target :position)
          (assoc (if (= :before pos) :before :after) anch))

      :else spec)))

(defmulti ^:private op-spec->patch
  "Build a patch according to the normalized operation kind."
  (fn [_spec _target op _idx] op))

(defn- replacement-spec-error
  [{:keys [qn address file new-body]} idx]
  (cond
    (and (str/blank? qn) (str/blank? address))
    {:err (str "op #" idx
               ": :qn, :address, or :target with qn required for :replace-form/:write-form")}
    (and (not (str/blank? address)) (str/blank? file))
    {:err (str "op #" idx ": :file required with :address")}
    (str/blank? new-body)
    {:err (str "op #" idx ": :new-body required for :replace-form/:write-form")}))

(defn- normalize-addressable-form-spec
  "Normalize the qn and file shared by replacement and deletion requests."
  [spec target]
  (assoc spec
         :qn (or (patch/target-qn target) (:qn spec))
         :file (or (:file spec) (patch/target-file target))))

(defn- replacement-patch
  [{:keys [qn address new-body file target target-line target-col]}]
  (patch/carto-patch
   :patch/replace-form
   (cond-> {:qn qn :address address :new-body new-body}
     file (assoc :file file)
     target (assoc :target target)
     target-line (assoc :target-line target-line)
     target-col (assoc :target-col target-col))))

(defn- replacement-spec->patch
  [spec target idx]
  (let [spec (normalize-addressable-form-spec spec target)]
    (or (replacement-spec-error spec idx)
        (replacement-patch (assoc spec :target target)))))

(defmethod op-spec->patch :write-form [spec target _op idx]
  (replacement-spec->patch spec target idx))

(defmethod op-spec->patch :replace-form [spec target _op idx]
  (replacement-spec->patch spec target idx))

(defmethod op-spec->patch :insert-form [spec target _op idx]
  (let [body (or (:body spec) (:new-body spec))
        file (or (:file spec) (patch/target-file target))]
    (cond
      (str/blank? file)
      {:err (str "op #" idx ": :file required for :insert-form")}
      (str/blank? body)
      {:err (str "op #" idx ": :body/:new-body required for :insert-form")}
      :else
      (patch/carto-patch :patch/insert-form
                         (cond-> {:file file :body body :after (:after spec)}
                           (:before spec) (assoc :before (:before spec))
                           target (assoc :target target))))))

(defn- positional-delete?
  [file target]
  (and (not (str/blank? file))
       (some? (patch/target-line target))))

(defn- delete-spec-error
  [{:keys [qn address file]} target idx]
  (cond
    (and (str/blank? qn) (str/blank? address)
         (not (positional-delete? file target)))
    {:err (str "op #" idx
               ": :qn, :address, :target with qn, or :file + :target-line"
               " required for :delete-form")}
    (and (not (str/blank? address)) (str/blank? file))
    {:err (str "op #" idx ": :file required with :address")}))

(defmethod op-spec->patch :delete-form [spec target _op idx]
  (let [spec (normalize-addressable-form-spec spec target)]
    (or (delete-spec-error spec target idx)
        (patch/carto-patch
         :patch/delete-form
         (cond-> (merge {:qn (:qn spec) :address (:address spec)}
                        (leading-comments/delete-flags spec))
           (:file spec) (assoc :file (:file spec))
           target (assoc :target target))))))

(defmethod op-spec->patch :create-file [spec _target _op idx]
  (let [content (or (:ns-form spec) (:content spec))]
    (cond
      (str/blank? (:file spec))
      {:err (str "op #" idx ": :file required for :create-file")}
      (str/blank? content)
      {:err (str "op #" idx ": :ns-form/:content required for :create-file")}
      :else
      (patch/carto-patch :patch/create-file
                         {:file (:file spec) :ns-form content}))))

(defn- require-spec-error
  [spec op idx]
  (cond
    (str/blank? (:file spec))
    {:err (str "op #" idx ": :file required for " op)}
    (str/blank? (:ns spec))
    {:err (str "op #" idx ": :ns required for " op)}))

(defmethod op-spec->patch :add-require [spec _target _op idx]
  (or (require-spec-error spec :add-require idx)
      (let [as (or (:as spec) (:alias spec))]
        (patch/carto-patch :patch/add-require
                           (cond-> {:file (:file spec) :ns (:ns spec)}
                             (not (str/blank? (some-> as str))) (assoc :as (str as))
                             (seq (:refer spec)) (assoc :refer (:refer spec)))))))

(defmethod op-spec->patch :remove-require [spec _target _op idx]
  (or (require-spec-error spec :remove-require idx)
      (patch/carto-patch :patch/remove-require
                         {:file (:file spec) :ns (:ns spec)})))

(defn- alias-def-spec-error
  [spec idx]
  (cond
    (str/blank? (:file spec))
    {:err (str "op #" idx ": :file required for :alias-def")}
    (str/blank? (:name spec))
    {:err (str "op #" idx ": :name required for :alias-def")}
    (str/blank? (:target-qn spec))
    {:err (str "op #" idx ": :target-qn required for :alias-def")}))

(defmethod op-spec->patch :alias-def [spec _target _op idx]
  (or (alias-def-spec-error spec idx)
      (patch/carto-patch :patch/alias-def
                         {:file (:file spec)
                          :name (:name spec)
                          :target-qn (:target-qn spec)
                          :visibility (or (:visibility spec) :private)
                          :anchor-before (:anchor-before spec)})))

(defn- insert-declare-spec-error
  [{:keys [file names]} idx]
  (cond
    (str/blank? file)
    {:err (str "op #" idx ": :file required for :insert-declare")}
    (or (nil? names) (not (sequential? names)) (empty? names))
    {:err (str "op #" idx ": :names required for :insert-declare "
               "(non-empty seq of strings)")}))

(defmethod op-spec->patch :insert-declare [spec _target _op idx]
  (or (insert-declare-spec-error spec idx)
      (patch/carto-patch :patch/insert-declare
                         {:file (:file spec)
                          :names (vec (:names spec))
                          :after-ns? (if (contains? spec :after-ns?)
                                       (boolean (:after-ns? spec))
                                       true)})))

(defn- edn-spec-error
  [{:keys [file key-path]} op idx]
  (cond
    (str/blank? file)
    {:err (str "op #" idx ": :file required for " op)}
    (not (str/ends-with? file ".edn"))
    {:err (str "op #" idx ": " op " requires a .edn file")}
    (not (and (vector? key-path) (seq key-path)))
    {:err (str "op #" idx ": non-empty :key-path vector required for " op)}))

(defmethod op-spec->patch :edn-assoc-in [spec _target _op idx]
  (or (edn-spec-error spec :edn-assoc-in idx)
      (when (str/blank? (:new-body spec))
        {:err (str "op #" idx ": :new-body required for :edn-assoc-in")})
      (patch/carto-patch :patch/edn-assoc-in
                         {:file (:file spec) :key-path (:key-path spec)
                          :new-body (:new-body spec)})))

(defmethod op-spec->patch :edn-dissoc-in [spec _target _op idx]
  (or (edn-spec-error spec :edn-dissoc-in idx)
      (patch/carto-patch :patch/edn-dissoc-in
                         {:file (:file spec) :key-path (:key-path spec)})))

(defmethod op-spec->patch :default [spec _target _op idx]
  {:err (str "op #" idx ": unknown :op '" (pr-str (:op spec))
             "' -- valid: :write-form/:replace-form, :insert-form, "
             ":delete-form, :create-file, :add-require, :remove-require, "
             ":alias-def, :insert-declare, :edn-assoc-in, :edn-dissoc-in; "
             "text ops (a transaction of their own): :raw-splice, "
             ":find-replace, :coll-insert")})

(defn- spec->patch*
  [{:keys [op] :as spec} idx]
  (op-spec->patch spec (patch/coerce-target spec) (coerce-op-kw op) idx))

(defn- spec->patch
  "Convert one normalized op-spec map into a CartoPatch ADT value, or
   {:err msg} on validation failure. `idx` is the 0-based position of
   the spec inside the input :ops vec -- used to anchor error messages."
  [spec idx]
  (let [spec (positional-insert-spec spec idx)]
    (if (:err spec)
      spec
      (spec->patch* spec idx))))

(defn- coerce-ops
  "Coerce :ops input into a vec of op-spec maps. Returns
   {:ok [spec ...]} on success or {:err msg} on validation failure.

   Only sequential collections are accepted — :ops is order-significant
   for atomic execution, so a map form is rejected (use U1.2's
   multi-datalog if you want unordered named bag semantics)."
  [ops]
  (cond
    (nil? ops)
    {:err "ops is required (non-empty vec of op-spec maps); pass :ops, e.g. [{:op :write-form :qn \"a.b/f\" :new-body \"...\"}] (describe :of refactor-tx lists the op shapes)"}

    (not (sequential? ops))
    {:err (str "ops must be a sequential collection; got " (type ops))}

    (empty? ops)
    {:err "ops vec is empty"}

    (not-every? map? ops)
    {:err "every entry in ops must be a map of {:op kw, ...}"}

    :else
    {:ok (vec ops)}))

(defn- build-patch
  "Walk op-specs left-to-right, accumulating CartoPatch leaves. Returns
   {:ok composite-patch} or {:err msg}. Empty ops are caught upstream by
   `coerce-ops`, so this fn never produces an :patch/empty result."
  [op-specs]
  (loop [remaining op-specs
         idx       0
         acc       []]
    (if (empty? remaining)
      {:ok (apply patch/concat-patch acc)}
      (let [spec (first remaining)
            res  (spec->patch spec idx)]
        (if (:err res)
          res
          (recur (rest remaining) (inc idx) (conj acc res)))))))

(defn- edge-declarations
  "Return declared call-edge allowances from one tx/op map."
  [m]
  (or (:allowed-new-edges m)
      (:allowed_new_edges m)
      (:allow-new-call-edges m)
      (:allow_new_call_edges m)
      []))

(defn- declared-new-edges
  "Return all declared new call edges for a transaction."
  [params op-specs]
  (vec (mapcat edge-declarations (cons params op-specs))))

(defn- declared-missing-requires
  "Return caller-declared missing-require waivers for a transaction:
   [{:ns caller-ns :needs callee-ns} ...]. Accepts kebab and snake keys."
  [params]
  (let [v (or (:allowed-missing-requires params)
              (:allowed_missing_requires params))]
    (if (sequential? v) (vec v) [])))

(defn- refactor-tx-flags
  "Normalize boolean aliases for tx control flags, and carry the explicit
   containment :root (nil when the key is absent or blank).

   :preview? honours every spelling `common/preview-requested?` reads, so
   `:preview true` previews instead of applying the transaction.

   :gate carries the caller's explicit iso-gate opt-out (`:skip-verify? true`
   or `:verify? false`, in every spelling `common/iso-gate-opts` reads), so
   refactor-tx honours the same flags rewrite and extract-namespace do.

   :repair-aliases? is the opt-in stale-alias repair of load verification."
  [{:keys [preview_
           verify-load? verify_load?
           rollback-on-load-fail? rollback_on_load_fail?
           repair-aliases? repair_aliases?
           root] :as params}]
  {:preview? (or (common/preview-requested? params) (true? preview_))
   :gate (select-keys (common/iso-gate-opts params) [:skip-verify? :verify?])
   :verify-load? (or verify-load? verify_load?)
   :rollback-on-load-fail? (or rollback-on-load-fail?
                               rollback_on_load_fail?)
   :repair-aliases? (true? (or repair-aliases? repair_aliases?))
   :root (when (and (string? root) (not (str/blank? root))) root)})

(defn- apply-options
  "Return patch-apply options for tx execution.

   A :root re-anchors path containment on that directory INSTEAD of the
   scope's project root, and disarms the KG isomorphism reconform, which is
   keyed to the scope. :scope is still forwarded: it remains the transaction's
   attribution, it just stops being the containment anchor.

   The caller's iso-gate opt-out (:gate of FLAGS) is forwarded as-is, so
   `:skip-verify? true` / `:verify? false` reach `apply-patch!`."
  [pid flags declared-edges declared-missing]
  (cond-> (merge {:scope pid} (:gate flags))
    (:preview? flags) (assoc :preview? true)
    (:root flags) (assoc :root (:root flags))
    (:verify-load? flags) (assoc :verify-load? true)
    (:rollback-on-load-fail? flags) (assoc :rollback-on-load-fail? true)
    (:repair-aliases? flags) (assoc :repair-aliases? true)
    (seq declared-edges) (assoc :allowed-new-edges declared-edges)
    (seq declared-missing) (assoc :allowed-missing-requires declared-missing)))

(defn- created-file-paths
  "Paths of every :create-file op in the normalized op-specs."
  [op-specs]
  (into []
        (keep (fn [{:keys [op file]}]
                (when (= :create-file (coerce-op-kw op)) file)))
        op-specs))

(defn- noop-ops
  "Indexes of executed ops that changed nothing on disk (`:changed? false` or
   `:unchanged? true`). A summary counts REQUESTS (requires-added 1); this says
   which of them the file did not take, so a no-op cannot read as an edit."
  [results]
  (into []
        (keep-indexed (fn [i r]
                        (when (and (map? r)
                                   (or (false? (:changed? r)) (:unchanged? r)))
                          {:op-index i
                           :reason   (or (:reason r) :unchanged)})))
        results))

(defn- honest-summary
  "The patch summary counts REQUESTS. An :add-require the file already held
   (result :op :add-require, :changed? false) is not a require added: subtract
   it from :requires-added and report it as :requires-unchanged."
  [summary results]
  (let [n (count (filter (fn [r]
                           (and (map? r)
                                (= :add-require (:op r))
                                (false? (:changed? r))))
                         results))]
    (cond-> summary
      (pos? n) (-> (update :requires-added - n)
                   (assoc :requires-unchanged n)))))

(defn- success-payload
  "Return successful refactor-tx response data."
  [pid flags summary declared-edges data]
  (cond-> {:command  "refactor-tx"
           :ok?      true
           :scope    pid
           :preview? (boolean (:preview? flags))
           :summary  (honest-summary summary (:results data))}
    (:root flags)
    (assoc :root (:root flags))

    (seq declared-edges)
    (assoc :allowed-new-edges (count declared-edges))

    (contains? data :ops-executed)
    (assoc :ops-executed (:ops-executed data))

    (contains? data :files-changed)
    (assoc :files-changed (:files-changed data))

    (contains? data :verified?)
    (assoc :verified? (:verified? data))

    ;; Per-file hunk count: an op that rewrote more regions than it addressed
    ;; is visible here, not only in a later `git diff`.
    (contains? data :hunks)
    (assoc :hunks (:hunks data))

    (seq (noop-ops (:results data)))
    (assoc :noop-ops (noop-ops (:results data)))

    ;; Surfaced, not silently dropped: the gate abstained and the caller has
    ;; to be able to see that no :verified? was ever produced.
    (contains? data :verify-skipped)
    (assoc :verify-skipped (:verify-skipped data))

    (contains? data :load-verify)
    (assoc :load-verify (:load-verify data))

    (:preview? data)
    (assoc :preview-summary (:summary data))))

(defn- failure-payload
  "Return failed refactor-tx response data."
  [pid flags summary declared-edges result]
  (cond-> {:command  "refactor-tx"
           :ok?      false
           :error    (:error result)
           :scope    pid
           :preview? (boolean (:preview? flags))
           :summary  summary}
    (:root flags)
    (assoc :root (:root flags))

    (seq declared-edges)
    (assoc :allowed-new-edges (count declared-edges))

    (contains? result :rollback-ok?)
    (assoc :rollback-ok? (:rollback-ok? result))

    (contains? result :failed-op)
    (assoc :failed-op (pr-str (:failed-op result)))

    (contains? result :reason)
    (assoc :reason (:reason result))

    (contains? result :detail)
    (assoc :detail (pr-str (:detail result)))

    (contains? result :ops-before-failure)
    (assoc :ops-before-failure (:ops-before-failure result))

    (contains? result :load-verify)
    (assoc :load-verify (:load-verify result))))

;; =============================================================================
;; Public handler
;; =============================================================================

(defn handle-refactor-tx
  "Run multiple structural edits atomically. On commit (non-preview), every
   :create-file op dispatches a re-scan so the new file is indexed off disk
   (cache-independent), matching handle-create-file's behavior.

   A non-blank :root aims the transaction at a tree the scoped index does not
   describe (a detached git worktree): it becomes the containment anchor in
   place of the scope's project root, and the re-scan dispatch is skipped --
   indexing worktree paths under the scope's project id is precisely the index
   pollution :root exists to avoid. Containment, atomicity and rollback are
   unchanged; only the index reconform abstains.

   Ops whose targets a FOREIGN language tier owns run on that tier's own
   transaction (`handlers.foreign-tx`): planned pure, gated by the tier's
   formatter, its module check and the graph isomorphism, rolled back on
   either gate. `foreign-tx/refactor-tx` answers nil when no op is foreign,
   so the Clojure path is unchanged.

   Text ops run through `text-tx/run-text-tx!` when EVERY op is one of them;
   a tx mixing text and structural ops is refused:
     :raw-splice   {:file :new-text} plus :line-range {:start {:line :col}
                   :end {:line :col}} (1-based, end-exclusive) | :byte-range
                   {:start :end} (0-based UTF-8, end-exclusive) | the flat
                   :start-line/:start-col/:end-line/:end-col/:start-byte/:end-byte
     :find-replace {:file :find :replace :expect?} (expect default 1, the exact
                   number of non-overlapping literal matches)
     :coll-insert  {:file :name|:qn :element :coll-path? :index?}
   Coordinates and match counts address the file's bytes as the earlier ops
   of the same tx left them. Every file is written under its lock and
   journaled as ONE ActionCommit; a plan, verdict or drift failure writes
   nothing; a failed write or journal rolls back, and a rollback that itself
   fails answers :applied? true with :files-left-modified."
  [{:keys [ops scope] :as params}]
  (let [flags   (refactor-tx-flags params)
        pid     (config/resolve-scope-or-pwd scope)
        coerced (coerce-ops ops)]
    (cond
      (:err coerced)
      (error-result (:err coerced))

      ;; Text ops (raw-splice / find-replace / coll-insert) run as ONE
      ;; overlay-planned transaction with ONE ActionCommit (`text-tx`).
      (every? text-tx/text-op? (:ok coerced))
      (text-result (text-tx/run-text-tx! (:ok coerced)
                                         {:scope    (or (:root flags) pid)
                                          :preview? (:preview? flags)}))

      (some text-tx/text-op? (:ok coerced))
      (error-result (str "refactor-tx: text ops (:raw-splice, :find-replace, "
                         ":coll-insert) run as a transaction of their own; "
                         "split them from the structural ops"))

      :else
      (or
       (foreign-tx/refactor-tx (assoc params :ops (:ok coerced)))
       (let [op-specs         (:ok coerced)
             declared-edges   (declared-new-edges params op-specs)
             declared-missing (declared-missing-requires params)
             built            (build-patch op-specs)]
         (cond
           (:err built)
           (error-result (:err built))

           :else
           (let [composite (:ok built)
                 summary   (patch/patch-summary composite)
                 opts      (apply-options pid flags declared-edges
                                          declared-missing)
                 _         (log/info "refactor-tx:"
                                     (:ops summary) "ops across"
                                     (count (:files-affected summary))
                                     "file(s) preview?="
                                     (boolean (:preview? flags))
                                     "root=" (:root flags))
                 result    (patch-apply/apply-patch! composite opts)]
             (cond
               (r/ok? result)
               (do
                 (when-not (or (:preview? flags) (:root flags))
                   (doseq [f (created-file-paths op-specs)]
                     (r/rescue nil
                       (propagation/dispatch-re-scan! {:file f :scope pid}))))
                 (text-result (success-payload pid flags summary declared-edges
                                               (:ok result))))

               (r/err? result)
               (text-result (failure-payload pid flags summary declared-edges
                                             result))

               :else
               (error-result (str "refactor-tx: unexpected apply-patch! "
                                  "result shape: " (pr-str result)))))))))))