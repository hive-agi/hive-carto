;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.vcs-refactor
  "M3.6 carto-vcs-refactor — transactional refactor unit.

   Orchestrates the existing `apply-patch!` (file rollback + verify-
   isomorphism) inside a KG branch, so a failed refactor leaves the
   mainline KG state untouched. Composition only — every primitive
   already exists; this ns is the seam.

   ## Pipeline

       capture origin-branch + origin-snapshot
       ↓
       branch! :refactor/<uuid>      (KG branches off mainline)
       ↓
       apply-patch! patch opts        (file edits + verify-isomorphism)
       ↓
       success → checkout origin-branch + merge! :refactor/<uuid>
       failure → checkout origin-branch                      ;; KG-side rollback
                 (refactor branch left orphan for forensics)

   ## Safety

   - Read-only when `:preview? true` — runs apply-patch! preview only,
     never branches the KG.
   - When Yggdrasil is unavailable (`(versioning-available?) → false`)
     the recipe degrades to plain `apply-patch!` and emits a warning.
     File-level rollback still works; only the KG-branch layer is missed.
   - Refactor branches are NEVER auto-deleted on failure — kept for
     forensics. Operators clean them up via `delete-branch!` once
     reviewed.

   Composes:
     - `apply-patch!`                                       (file-level transactional)
     - `kg/versioning/{branch! current-branch checkout merge!}`  (KG-level)

   Pairs with an earlier design decision (KG-mutate safety) by
   making rollback automatic — the operator never has to remember to
   restore state after a botched refactor."
  (:require [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-spi.log.ports :as log]))

;; ============================================================================
;; Versioning bridge — soft-resolved so hive-knowledge doesn't compile-couple
;; to hive-mcp.knowledge-graph.versioning.
;; ============================================================================

(defn- versioning-fn
  "Resolve `hive-mcp.knowledge-graph.versioning/<sym>` or nil."
  [sym]
  (r/rescue nil
    (requiring-resolve (symbol "hive-mcp.knowledge-graph.versioning"
                               (name sym)))))

(defn- versioning-available?
  "True iff Yggdrasil is loaded AND a versioned system is active."
  []
  (boolean
   (when-let [avail (versioning-fn 'versioning-available?)]
     (and (avail)
          (when-let [sys-fn (versioning-fn 'get-versioned-system)]
            (some? (sys-fn)))))))

(defn- safe-call
  "Invoke `f` with `args`, returning nil on any throw + a debug log."
  [label f & args]
  (try (apply f args)
       (catch Throwable t
         (log/debug (str "vcs-refactor " label " failed:") (.getMessage t))
         nil)))

;; ============================================================================
;; Pure — branch name minting
;; ============================================================================

(defn refactor-branch-name
  "Mint a fresh `:refactor/<short-uuid>` branch keyword. Pure-ish — the
   randomness is the only impure bit, easily redirected via `with-redefs`."
  []
  (keyword (str "refactor/" (subs (str (random-uuid)) 0 8))))

;; ============================================================================
;; Pure — outcome shape
;; ============================================================================

(defn- result-with-vcs-meta
  "Decorate the apply-patch! result with VCS-layer metadata. Pure."
  [base-result {:keys [branch origin-branch origin-snapshot mode]}]
  (cond-> base-result
    branch          (assoc :refactor-branch branch)
    origin-branch   (assoc :origin-branch   origin-branch)
    origin-snapshot (assoc :origin-snapshot origin-snapshot)
    mode            (assoc :vcs-mode        mode)))

;; ============================================================================
;; The orchestrator
;; ============================================================================

(defn refactor!
  "Apply `patch` inside a KG refactor branch.

   `opts` keys (all optional):
     :scope      — project-id forwarded to apply-patch!'s verify-isomorphism
     :preview?   — dry-run, no KG branch, no file writes
     :branch     — explicit branch name (keyword); minted when omitted
     :degrade?   — when versioning unavailable, run plain apply-patch!
                   (default true). Set false to fail fast.
     All other options — including :allowed-new-edges, :verify-load?,
     :rollback-on-load-fail?, and :post-verify — pass through unchanged.

   Returns hive-dsl Result:

     (r/ok {:ok? true :ops-executed N :files-changed [...]
            :verified? bool
            :refactor-branch :refactor/abc12345
            :origin-branch   :main
            :origin-snapshot \"uuid…\"
            :vcs-mode        :branched | :degraded | :preview})

     (r/err :verify-failed {:rollback-ok? bool :detail iso-fault-map
                            :refactor-branch :refactor/abc12345
                            :vcs-mode        :branched | :degraded})

     (r/err :rollback {:rollback-ok? bool :failed-op op :reason kw …})"
  ([patch] (refactor! patch {}))
  ([patch {:keys [scope preview? branch degrade?]
           :or   {degrade? true}
           :as   _opts}]
   (cond
     ;; Preview: short-circuit, never touch KG.
     preview?
     (let [res (patch-apply/apply-patch! patch (assoc (dissoc _opts :branch :degrade?) :preview? true))]
       (if (r/ok? res)
         (r/ok (result-with-vcs-meta (:ok res) {:mode :preview}))
         res))

     ;; Versioning unavailable — degrade or fail.
     (not (versioning-available?))
     (if degrade?
       (do (log/warn "vcs-refactor: Yggdrasil unavailable — degrading to "
                     "apply-patch! without KG branch")
           (let [res (patch-apply/apply-patch! patch (dissoc _opts :branch :degrade?))]
             (if (r/ok? res)
               (r/ok (result-with-vcs-meta (:ok res) {:mode :degraded}))
               (r/err (:error res)
                      (result-with-vcs-meta (dissoc res :error)
                                            {:mode :degraded})))))
       (r/err :versioning-unavailable
              {:reason "Yggdrasil not loaded or no active versioned system"
               :hint   "Pass :degrade? true to fall back to apply-patch!"}))

     :else
     (let [origin-branch    (safe-call "current-branch"
                                       (versioning-fn 'current-branch))
           origin-snapshot  (safe-call "snapshot-id"
                                       (versioning-fn 'snapshot-id))
           target-branch    (or branch (refactor-branch-name))
           branch-fn        (versioning-fn 'branch!)
           checkout-fn      (versioning-fn 'checkout)
           merge-fn         (versioning-fn 'merge!)
           branched?        (safe-call "branch!" branch-fn target-branch)]
       (cond
         (nil? branched?)
         (do (log/warn "vcs-refactor: branch! failed — degrading to apply-patch!")
             (let [res (patch-apply/apply-patch! patch (dissoc _opts :branch :degrade?))]
               (if (r/ok? res)
                 (r/ok (result-with-vcs-meta (:ok res) {:mode :degraded}))
                 (r/err (:error res)
                        (result-with-vcs-meta (dissoc res :error)
                                              {:mode :degraded})))))

         :else
         (let [vcs-meta {:branch          target-branch
                         :origin-branch   origin-branch
                         :origin-snapshot origin-snapshot
                         :mode            :branched}
               res      (patch-apply/apply-patch! patch (dissoc _opts :branch :degrade?))]
           (cond
             (r/ok? res)
             ;; Success: return to origin + merge the refactor in.
             (do (safe-call "checkout-origin" checkout-fn origin-branch)
                 (safe-call "merge!" merge-fn target-branch)
                 (log/info "vcs-refactor merged"
                           {:branch target-branch :origin origin-branch})
                 (r/ok (result-with-vcs-meta (:ok res) vcs-meta)))

             :else
             ;; Failure: checkout origin (KG-side rollback). Keep the
             ;; refactor branch around for forensics — never auto-delete.
             (do (safe-call "checkout-origin-on-failure" checkout-fn origin-branch)
                 (log/warn "vcs-refactor failed, KG returned to origin"
                           {:branch        target-branch
                            :origin-branch origin-branch
                            :reason        (:error res)})
                 (r/err (:error res)
                        (result-with-vcs-meta (dissoc res :error)
                                              vcs-meta))))))))))
