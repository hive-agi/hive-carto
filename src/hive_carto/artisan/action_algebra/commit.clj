;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.commit
  "Action Algebra — the `commit!` verb: the effectful boundary.

   `core/plan` produces a VALUE (the verdict). `commit!` is the one place
   that turns a verdict into a change on disk AND a durable record in the
   log. It is the only namespace in the submodule that touches both the
   filesystem and the datahike store, keeping every layer below it pure.

   Pipeline:
     1. guard — verdict must be law-ok with a compiled patch
     2. snapshot the touched files (pre-edit bytes — the byte-exact fallback)
     3. apply the patch via `patch-apply/apply-patch!` (self-rolls-back on failure)
     4. on success — append an ActionCommit (parent = current HEAD) and advance HEAD
     5. on failure — return the error; append NOTHING

   The conformal KG-edge writes the verdict predicts are a SEPARATE,
   advisory effect (never blocks `commit!`)."
  (:require [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.kg-edges :as kge]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.verify :as av]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.carto-editing.behavior-iso :as biso]
            [hive-carto.carto-editing.patch-apply :as papply]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.config :as cfg]
            [clojure.string :as str]
            [hive-carto.carto-editing.reprojection :as reprojection]
            [hive-carto.carto-editing.projection-lock :as plock]
            [hive-carto.carto-editing.reprojection-owed :as owed]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.artisan.carto.algebra.schema :as ps]
            [malli.core :as m]))

;; =============================================================================
;; Touched-file resolution (for the pre-edit snapshot)
;; =============================================================================

(defn touched-files
  "File paths a `patch` will touch, resolving qn-based ops through
   `ctx :file-of` (qn -> file) when the op carries no explicit `:file`.
   Mirrors `patch-apply`'s internal collection but reads ctx instead of a
   scope, so this stays decoupled and pure."
  [patch ctx]
  (let [file-of (:file-of ctx {})]
    (->> (patch/flatten-patch patch)
         (mapcat (fn [op]
                   (adt-case patch/CartoPatch op
                     :patch/delete-form    [(or (:file op) (get file-of (:qn op)))]
                     :patch/replace-form   [(or (:file op) (get file-of (:qn op)))]
                     :patch/alias-def      [(:file op)]
                     :patch/insert-form    [(:file op)]
                     :patch/add-require    [(:file op)]
                     :patch/remove-require [(:file op)]
                     :patch/remove-import  [(:file op)]
                     :patch/create-file    [(:file op)]
                     :patch/edn-assoc-in   [(:file op)]
                     :patch/edn-dissoc-in  [(:file op)]
                     :patch/insert-declare [(:file op)]
                     :patch/empty          []
                     :patch/concat         [])))
         (filter (every-pred string? seq))
         distinct
         vec)))

(defn touched-qns
  "Qualified names a `patch` reads/writes — the qns each op anchors on. PURE
   (a literal patch exercises it). The foundation for Phase-3 `:commit/touches-qn`
   KG edges (commit ↔ qn): file-anchored ops (insert/require/import/create-file)
   carry no qn and contribute nothing. Returns a distinct vec, no nils."
  [patch]
  (->> (patch/flatten-patch patch)
       (mapcat (fn [op]
                 (adt-case patch/CartoPatch op
                   :patch/delete-form    [(:qn op)]
                   :patch/replace-form   [(:qn op)]
                   :patch/alias-def      [(:qn op)]
                   :patch/insert-form    []
                   :patch/add-require    []
                   :patch/remove-require []
                   :patch/remove-import  []
                   :patch/create-file    []
                   :patch/edn-assoc-in   []
                   :patch/edn-dissoc-in  []
                   :patch/insert-declare []
                   :patch/empty          []
                   :patch/concat         [])))
       (filter (every-pred string? seq))
       distinct
       vec))

;; =============================================================================
;; commit!
;; =============================================================================

(defn- apply-opts [ctx]
  (select-keys ctx [:scope :allowed-new-edges]))

(defn- behavior-anchor-qns
  "qns whose observable behaviour the refactor must preserve: the action's
   primary qn plus its resolved callers (ctx `:callers`). Drives the Law 3
   POST-apply isomorphism/behaviour check."
  [verdict ctx]
  (let [qn      (:qn (:action verdict))
        callers (get-in ctx [:callers qn] #{})]
    (vec (cond-> (set callers) qn (conj qn)))))

(defn- files->scope
  "Canonical project-id owning `files`, when derivable — for a scopeless commit.
   Guards against resolve-scan-scope's cwd/default fallback: a project-id is
   accepted only when its canonical project-dir actually CONTAINS the file, so a
   file outside every project (e.g. a /tmp fixture) yields nil and NO spurious
   scan of the server's default project. The first file that resolves wins."
  [files]
  (some (fn [f]
          (when (string? f)
            (when-let [pid (:project-id (r/rescue nil (cfg/resolve-scan-scope f)))]
              (let [pdir (:project-dir (r/rescue nil (cfg/resolve-scan-scope pid)))]
                (when (and (string? pdir) (str/starts-with? f pdir)) pid)))))
        files))

(def ^:dynamic *scan-files!*
  "Incremental scan port, (fn [{:keys [scope files]}]) -> scan report. Holds
   the Var, so hot reload and test bindings reach every re-projection."
  #'scan/scan-files!)

(defn refresh-carto-kg!
  "Re-scan the touched `files` so the carto snippet index + caller edges follow the
   just-applied change on disk, keeping the KG conformal (so a later undo/merge
   resolves the CURRENT callers). Never throws: a failure is reported in the
   answer. `scope` may be nil; it is then DERIVED from the touched files'
   owning project (`files->scope`), so a scopeless action_plan/commit still
   refreshes the KG (AA-COMMIT-KG-REFRESH). nil without files or a resolvable
   scope.

   The single entry point of every KG re-projection: it holds the files'
   projection locks (`projection-lock`) from reading them to its KG write,
   then settles the scan report against the files' hashes before and after
   (`reprojection/settle`). Callers judge the answer with
   `reprojection/succeeded?`: only then may a commit's owed marker clear.
   A thrown scan or a lock timeout answers {:errors [reason]}.

   A re-projection that succeeded also settles the files' non-commit debt
   (`reprojection-owed`): a write-form whose snippet or edge re-projection
   failed is owed until a whole-file re-projection like this one lands."
  [files scope]
  (let [sc (or scope (files->scope files))]
    (when (and sc (seq files))
      (try
        (slots/check-graph-write!)
        (plock/with-projection-locks* files
          (fn []
            (slots/check-graph-write!)
            (let [before (plock/disk-hashes files)
                  report (*scan-files!* {:scope sc :files (vec files)})
                  settled (reprojection/settle report before (plock/disk-hashes files))]
              ;; Some scan stages report write failures instead of throwing.
              (slots/check-graph-write!)
              (when (reprojection/succeeded? settled)
                (owed/clear! files))
              settled)))
        (catch Throwable t
          (let [why (str "KG re-projection threw: " (or (ex-message t) t))]
            (when (#{:carto/graph-store-stuck :carto/graph-write-timeout} (:error (ex-data t)))
              (doseq [file files] (owed/mark! file sc why)))
            {:errors [why]}))))))

(defn- gone?
  "True when `file` is an absolute path that no longer exists. Owed markers
   outlive the worktrees they were written in; a boot-time reconcile must not
   re-scan a path that is gone. A relative path is never judged gone, since it
   would resolve against user.dir rather than its scope."
  [file]
  (let [f (java.io.File. (str file))]
    (and (.isAbsolute f) (not (.exists f)))))

(defn reconcile-owed-files!
  "Re-project every file a NON-commit write left owed (`reprojection-owed`):
   a write-form, insert-form or delete-form whose snippet or edge
   re-projection failed. Each goes through `refresh-carto-kg!`, which clears
   the file only when `reprojection/succeeded?` accepts its report; a file
   that fails again stays owed. -> {:reconciled [{:file :scope}] :owed N}."
  []
  (let [owed (owed/owed)
        done (keep (fn [{:keys [file scope]}]
                     (cond
                       ;; Gone from disk (a removed worktree): nothing left to
                       ;; re-project, and a re-scan would only walk the
                       ;; workspace looking for it.
                       (gone? file)
                       (do (owed/clear! [file])
                           {:file file :scope scope :gone? true})

                       (reprojection/succeeded? (refresh-carto-kg! [file] scope))
                       {:file file :scope scope}))
                   owed)]
    {:reconciled (vec done) :owed (count owed)}))

(defn reconcile-unreprojected-commits!
  "Boot-time reconciliation: finish every post-commit carto re-projection a crash
   (or a swallowed re-scan failure) left owed. For each commit whose
   :commit/reproject-scope is still non-empty, re-scan its touched files (the
   snapshot keys — no ambient ctx) under the stored scope, then clear the marker
   only when `reprojection/succeeded?` accepts the answer.
   Best-effort per commit; a re-scan that fails leaves the marker for the next
   boot. Idempotent. Wire from the hive-knowledge boot hook; the returned
   {:reconciled [{:commit-id :scope :files :rescanned?} ...] :owed N} is the
   auditable record. Files a non-commit write left owed are reconciled too
   (`reconcile-owed-files!`), reported under :files."
  []
  (let [owed (r/rescue [] (store/commits-owing-reprojection))
        done (keep
              (fn [{:keys [commit/id commit/reproject-scope]}]
                (let [c     (r/rescue nil (store/load-commit id))
                      ;; Files of a removed worktree drop out; a commit left
                      ;; with none clears below instead of forcing a re-scan.
                      files (vec (remove gone? (keys (:commit/snapshot c))))]
                  (cond
                    (empty? files)
                    (do (store/clear-reproject-scope! id)
                        {:commit-id id :scope reproject-scope :files [] :rescanned? false})

                    (reprojection/succeeded? (refresh-carto-kg! files reproject-scope))
                    (do (store/clear-reproject-scope! id)
                        {:commit-id id :scope reproject-scope :files files :rescanned? true})

                    :else nil)))
              owed)]
    {:reconciled (vec done) :owed (count owed)
     :files      (r/rescue {:reconciled [] :owed 0} (reconcile-owed-files!))}))

(defn- verify-plan
  "Decide whether the behaviour oracle runs for this commit. Runs by default for
   behaviour-preserving verbs (laws-for ⊇ behaviour-preserved). An explicit ctx
   `:verify-behavior?` forces it on (true) or off (false); a nil/absent flag
   falls through to the verb default. Returns {:verify? :anchor-qns}."
  [verdict ctx]
  (let [flag    (:verify-behavior? ctx)
        verify? (cond (true? flag)  true
                      (false? flag) false
                      :else (av/requires-behavior-preserved? (:action verdict)))]
    {:verify?    verify?
     :anchor-qns (when verify? (behavior-anchor-qns verdict ctx))}))

(defn- run-oracle
  "Run structural-iso and behavioural verification on an applied patch.
   Return the verify Result, or nil when it is disabled or throws."
  [{:keys [verify? anchor-qns]} pre-binds files ctx]
  (when verify?
    (r/rescue nil
      (biso/verify-iso-and-behavior
       {:anchor-qns        (set anchor-qns)
        :samples-by-qn     (:samples-by-qn ctx {})
        :pre-bindings      pre-binds
        :changed-files     files
        :scope             (:scope ctx)
        :allowed-new-edges (:allowed-new-edges ctx)
        :auto-gen?         true}))))

(defn- oracle-rescan
  "The `:rescan` report of verify Result `bres`, from its ok payload or from
   an error's data; nil when absent."
  [bres]
  (when (map? bres)
    (or (get-in bres [:ok :rescan]) (:rescan bres))))

(defn oracle-refreshed-kg?
  "Pure: did the behaviour oracle's structural leg already re-project the carto
   KG for this commit? True only when the commit ctx names an explicit `scope`
   (so the oracle and refresh-carto-kg! scan under the SAME scope; a scopeless
   oracle resolves its own scope and proves nothing about the derived one) and
   the verify Result `bres` carries a `:rescan` report with status `:ok`, read
   from the ok payload or from an error's data. Any other disposition
   (:skipped-by-caller, :async, :failed, absent) is false, so the commit falls
   back to its own refresh (CARTO-PERF-COMMIT-DOUBLESCAN).

   The 4-arity is the full gate `append-action-commit!` uses: the oracle ran
   under the files' projection locks, and its rescan report, settled against
   the file hashes `before` and `after` the oracle
   (`reprojection/settle`), passes `reprojection/succeeded?`, the same rule
   refresh-carto-kg! is judged by. nil hashes (the oracle ran unlocked) are
   false."
  ([bres scope]
   (boolean
    (and (some? scope)
         (map? bres)
         (= :ok (:status (oracle-rescan bres))))))
  ([bres scope before after]
   (boolean
    (and (oracle-refreshed-kg? bres scope)
         (map? before)
         (map? after)
         (reprojection/succeeded?
          (reprojection/settle (oracle-rescan bres) before after))))))

(defn- rollback-violation
  "Fail-closed: roll the just-applied `files` back (bytes + live var image) and
   return the violation, carrying the honest verdict. Nothing is appended to the
   log. A file changed by someone else since `applied` wrote it is left alone
   (conditional rollback against the apply's post-images), which makes
   :rolled-back? false."
  [snapshot applied bres verification anchor-qns files]
  (let [rb (papply/rollback! snapshot (papply/post-images applied))]
    (biso/reload-changed-namespaces! files)
    (r/err :behavior-violation
           {:reason       :law/behavior-preserved
            :result       bres
            :verification verification
            :anchor-qns   anchor-qns
            :rolled-back? (true? rb)})))

(defn- append-action-commit!
  "Persist an ActionCommit for the applied patch, advance HEAD, re-project the
   carto KG (advisory), and return the r/ok result — stamped with the honest
   verdict when one was produced. The verdict and optional transition
   certificate are persisted on the commit, and so are the apply's post-image
   hashes, which a later snapshot undo checks before restoring a file. The
   owed re-projection is marked on the commit (:commit/reproject-scope) and
   cleared on success (CARTO-RBT-A4).

   `scope` is DERIVED from the touched files when ctx carries none (files->scope),
   so a scopeless action_plan/commit still owes + performs a KG re-projection
   (AA-COMMIT-KG-REFRESH) instead of silently drifting.

   ctx :defer-reprojection? marks the re-projection owed WITHOUT performing
   it: a caller holding a file lock (raw-splice) keeps that lock to the bytes
   and the history and hands the owed scan to its post-write pass, which
   clears the marker only on success; reconcile-unreprojected-commits! is the
   backstop.

   ctx :post-images ({canonical-path sha256}) is stored on the commit in place
   of the apply's own, for a caller that wrote the files outside `papply` (a
   foreign-tier transaction). ctx :skip-reprojection? true owes no Clojure KG
   re-projection at all: that caller's own tier already re-indexed the files,
   and the Clojure scanner must never be pointed at them."
  [verdict snapshot applied verification files ctx]
  (let [eff-scope (or (:scope ctx) (files->scope files))
        owes?     (boolean (and eff-scope (seq files)
                                (not (:skip-reprojection? ctx))))
        ;; The synchronous re-projection runs BEFORE the append, so the commit
        ;; is written once with its final marker: owed only when the
        ;; re-projection failed or was deferred. Every transaction path-copies
        ;; the index (incident 20261125132658-7db58723), so one tx per commit.
        ;; The oracle's clean rescan already counts (CARTO-PERF-COMMIT-DOUBLESCAN).
        still-owed? (and owes?
                         (or (:defer-reprojection? ctx)
                             (not (or (:kg-refreshed-by-oracle? ctx)
                                      (reprojection/succeeded?
                                       (refresh-carto-kg! files eff-scope))))))
        ;; Parent read, append and HEAD move are one transaction under the
        ;; history lock, and the move is a store CAS: concurrent commits chain
        ;; instead of forking the log.
        commit (store/with-history-lock
                (let [parent-id (:commit/id (store/head-commit))
                      c (alog/make-commit
                {:id              (str (java.util.UUID/randomUUID))
                 :parent-id       parent-id
                 :timestamp       (java.util.Date.)
                 :action          (:action verdict)
                 :patch           (:patch verdict)
                 :inverse         (:inverse verdict)
                 :inverse-action  (:inverse-action verdict)
                 :conformal-delta (:conformal-delta verdict)
                 :snapshot        snapshot
                 :post-images     (or (:post-images ctx)
                                      (papply/post-images applied))
                 :verification    verification
                 :certificate     (:certificate verdict)
                 :source-world    (or (:source-world verdict)
                                      (:source-world ctx))
                 :target-world    (or (:target-world verdict)
                                      (:target-world ctx))
                 :reproject-scope (when still-owed? eff-scope)})]
                  (store/append-commit! c {:advance-head [parent-id (:commit/id c)]})))]
    (if (store/skipped? commit)
      ;; Above the hard cap the log stored nothing and HEAD did not move: the
      ;; edit stays on disk, but no commit id is handed out for an undo.
      (r/err :action-log/skipped-hard-cap
             (cond-> {:skipped true :apply (:ok applied)}
               verification (assoc :verification verification)))
      (do
        ;; Phase-3 advisory: mirror the commit DAG + commit↔qn touches into the KG.
        ;; Opt-in so tests + the hot path never contend on :default unless asked.
        (when (:project-commit-edges? ctx)
          (kge/project-commit-edges! commit (touched-qns (:patch verdict))
                                     eff-scope (:commit-edge-slot ctx :default)))
        (r/ok (cond-> {:commit-id (:commit/id commit) :commit commit :apply (:ok applied)}
                verification (assoc :verification verification)))))))

(defn record-snapshot-action!
  "Journal an already-applied, non-CartoPatch edit as an ActionCommit.

   `snapshot` is the byte-exact pre-edit image used by the standard undo
   algebra. The forward patch is the CartoPatch identity and the inverse is nil,
   so undo deliberately selects its existing snapshot fallback. This keeps raw
   recovery mechanics in hive-shape while preserving Carto's durable history."
  [action snapshot files ctx]
  (append-action-commit!
   {:action action
    :patch patch/empty-patch
    :inverse nil
    :inverse-action nil}
   snapshot
   (r/ok {:files-touched (vec files)})
   nil
   (vec files)
   ctx))

(defn- run-oracle-locked
  "Run the oracle and, when its rescan may stand in for the commit's own
   re-projection (verify on, explicit ctx scope), hold the files' projection
   locks around it and read their hashes before and after, as
   refresh-carto-kg! does. Returns {:bres :before :after}; :before/:after are
   nil when the oracle ran unlocked, including when a lock was not acquired
   in time (the oracle still runs, and the commit then refreshes the KG
   itself)."
  [v pre-binds files ctx]
  (if (and (:verify? v) (:scope ctx) (seq files))
    (try
      (plock/with-projection-locks* files
        (fn []
          (let [before (plock/disk-hashes files)
                bres   (run-oracle v pre-binds files ctx)]
            {:bres bres :before before :after (plock/disk-hashes files)})))
      (catch clojure.lang.ExceptionInfo e
        (if (= :carto/projection-locked (:error (ex-data e)))
          {:bres (run-oracle v pre-binds files ctx)}
          (throw e))))
    {:bres (run-oracle v pre-binds files ctx)}))

(defn- apply-and-record!
  "Effectful core (post-guards): snapshot pre-state → apply → reload → verify →
   either fail-closed on a CONFIRMED divergence or append the commit. Blocks iff
   the honest verdict from `av/classify` is `:divergent`; an abstain lands with a
   `:verification` stamp. The reload after apply is what lets the behavioural leg
   observe POST behaviour (the live var image is otherwise stale); on the verified
   path the change is kept so that reloaded image is correct. One concern per step.

   The oracle runs under the files' projection locks (`run-oracle-locked`), so
   when its rescan settles clean the commit skips its own identical
   re-projection (CARTO-PERF-COMMIT-DOUBLESCAN)."
  [verdict ctx]
  (let [patch     (:patch verdict)
        v         (verify-plan verdict ctx)
        pre-binds (when (:verify? v) (biso/snapshot-bindings (:anchor-qns v)))
        files     (touched-files patch ctx)
        snapshot  (papply/snapshot-files! files)
        applied   (papply/apply-patch! patch (apply-opts ctx))]
    (if (r/err? applied)
      applied
      (do
        (when (:verify? v) (biso/reload-changed-namespaces! files))
        (let [{:keys [bres before after]} (run-oracle-locked v pre-binds files ctx)
              verification (when (:verify? v) (av/classify (:action verdict) bres))]
          (if (= :divergent (:verdict verification))
            (rollback-violation snapshot applied bres verification (:anchor-qns v) files)
            (append-action-commit! verdict snapshot applied verification files
                                   (cond-> ctx
                                     (oracle-refreshed-kg? bres (:scope ctx) before after)
                                     (assoc :kg-refreshed-by-oracle? true)))))))))

(defn commit!
  "Apply `verdict`'s patch and append an ActionCommit. `verdict` is the
   `(:ok ...)` value from `core/plan`; `ctx` carries `:file-of` (qn->file) and
   optional `:scope`.

   Law 3 (behaviour-preserved) is the POST-apply gate (see `verify-plan` /
   `apply-and-record!`): runs by default for behaviour-preserving verbs, samples
   via ctx `:samples-by-qn` or fdef auto-gen. Blocks only on a `:divergent`
   verdict; an abstain lands with a `:verification` stamp. A block rolls back and
   appends NOTHING — commit!'s all-or-nothing contract.

   Returns:
     r/ok  {:commit-id id :commit commit :apply <ok> [:verification verdict]}
     r/err :not-committable    — law violation or no compiled patch
     r/err :behavior-violation — verification blocked (already rolled back)
     r/err — propagated from `apply-patch!` (already rolled back)."
  [verdict ctx]
  (cond
    (not (boolean (get-in verdict [:law :ok?])))
    (r/err :not-committable {:reason :law-violation :law (:law verdict)})

    (nil? (:patch verdict))
    (r/err :not-committable {:reason :no-patch :patch-status (:patch-status verdict)})

    :else
    (apply-and-record! verdict ctx)))

;; =============================================================================
;; Contracts
;; =============================================================================

;; The effectful verbs (commit!, record-snapshot-action!, refresh-carto-kg!,
;; the reconcilers) write disk, the action-log store and the KG; they are
;; exempted with reasons in the action-algebra coverage gate rather than
;; contracted over generated input.

(def ^:private RescanBres
  "A verify Result as `oracle-refreshed-kg?` reads it: the `:rescan` report
   rides the ok payload or an error's data."
  [:maybe
   [:or
    [:map [:ok [:map [:rescan {:optional true} [:map [:status [:maybe :keyword]]]]]]]
    [:map [:error :keyword] [:rescan {:optional true} [:map [:status [:maybe :keyword]]]]]]])

(m/=> touched-files [:=> [:cat ps/Patch [:map [:file-of {:optional true} [:map-of :string :string]]]]
                     [:vector :string]])
(m/=> touched-qns [:=> [:cat ps/Patch] [:vector :string]])
(m/=> oracle-refreshed-kg? [:function
                            [:=> [:cat RescanBres [:maybe :string]] :boolean]
                            [:=> [:cat RescanBres [:maybe :string]
                                  [:maybe [:map-of :string :string]] [:maybe [:map-of :string :string]]]
                             :boolean]])
