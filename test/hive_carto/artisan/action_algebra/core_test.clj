;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.core-test
  "Schema-derived facets for the `plan` pipeline, and the ONE contract-coverage
   gate of the hive-carto-00 scope (the action-algebra namespaces plus the
   root addon/structural namespaces).

   Generators come from the contracts: `action/ActionSchema` and
   `ctx-schema/ctx-schema` drive every Action x ctx pair below."
  (:require [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.core :as core]
            [hive-carto.artisan.action-algebra.ctx-schema :as ctxs]
            [hive-carto.artisan.action-algebra.law :as law]
            [hive-carto.artisan.carto.algebra.schema :as ps]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.util :as mu]))

(def ^:private PatchCtx
  "ctx-schema with `:lowered` narrowed to its documented value: qn -> CartoPatch
   (compile-action docstring; resolve-ctx and derive only ever inject a built
   patch there). ctx-schema itself admits `[:map-of :string :any]`, so a
   generator drawing from it hands compile-action values no caller produces.
   `:proposed` is already exact (qn -> body string)."
  (mu/update ctxs/ctx-schema :lowered (constantly [:map-of :string ps/Patch])))

(def ^:private ActionCtx
  [:cat action/ActionSchema PatchCtx])

;; THEOREM: the conformal delta always names the primary qn as stale, and its
;; impact set is exactly the ctx callers of that qn.
(hst/deftrifecta-from-schema conformal-delta-names-the-touched-qn
  core/conformal-delta
  {:in  ActionCtx
   :out core/ConformalDelta
   :rel (fn [[a ctx] out]
          (let [qn (action/primary-qn a)]
            (and (contains? (:stale-snippets out) qn)
                 (= (:impact out) (get-in ctx [:callers qn] #{}))
                 (= (count (:supersede-edges out)) (count (:related-memories ctx []))))))
   :num-tests 30 :n-cases 4})

;; THEOREM: lowering is total over (Action, ctx) — an ok is a canonical patch,
;; anything else a typed refusal; a verb whose source is absent never fakes a
;; patch.
(hst/deftrifecta-from-schema compile-action-is-total
  core/compile-action
  {:in  ActionCtx
   :out core/CompileResult
   :rel (fn [[a ctx] out]
          (or (r/err? out)
              (some? (get-in ctx [:proposed (action/primary-qn a)]))
              (some? (get-in ctx [:lowered (action/primary-qn a)]))
              (some? (get-in ctx [:source (action/primary-qn a)]))
              (some? (:contract/target ctx))))
   :num-tests 30 :n-cases 4})

;; THEOREM: plan never compiles past a blocking law; an ok verdict carries the
;; same law verdict `law/check` gives, and `:reversible?` is backed by an
;; inverse or an inverse action.
(hst/deftrifecta-from-schema plan-respects-the-law-gate
  core/plan
  {:in  ActionCtx
   :out [:or [:map [:ok core/Verdict]] [:map [:error :keyword]]]
   :rel (fn [[a ctx] out]
          (if (r/ok? out)
            (let [v (:ok out)]
              (and (:ok? (:law v))
                   (= (:reversible? v) (boolean (or (:inverse v) (:inverse-action v))))
                   (= (:executable? (:consequence v)) (some? (:patch v)))))
            (or (= :ctx/invalid (:error out))
                (and (= :law-violation (:error out))
                     (not (:ok? (law/check (assoc ctx :action a))))))))
   :num-tests 30 :n-cases 4})

(deftest plan-lowers-make-pure-to-one-replace
  (let [a   (action/action :action/make-pure {:qn "a.b/f"})
        out (core/plan a {:proposed {"a.b/f" "(defn f [] 1)"}})
        v   (:ok out)]
    (is (r/ok? out))
    (is (= :compiled (:patch-status v)))
    (is (= [:patch/replace-form] (map :adt/variant (patch/flatten-patch (:patch v)))))
    (is (= :none (:inverse-kind v)))))

(deftest plan-defers-honestly-without-source
  (let [v (:ok (core/plan (action/action :action/make-pure {:qn "a.b/f"}) {}))]
    (is (nil? (:patch v)))
    (is (= :needs-source (:error (:patch-status v))))
    (is (false? (:reversible? v)))
    (is (some? ps/Patch))))

;; =============================================================================
;; The gate (hive-carto-00 scope)
;; =============================================================================

(deftest-contract-coverage every-batch-00-fn-is-contracted-or-exempt
  {:paths  ["src/hive_carto/artisan/action_algebra"
            "src/hive_carto/carto_init.clj"
            "src/hive_carto/contracts_provider.clj"
            "src/hive_carto/init.clj"
            "src/hive_carto/merge.clj"
            "src/hive_carto/resolve.clj"
            "src/hive_carto/structural.clj"]
   ;; The store, store.blobs, store.refs, tier, undo, verdict-cache and verify
   ;; namespaces under action_algebra were contracted in batch hive-carto-01.
   :exempt
   {'hive-carto.resolve/try-resolve
    "the late-binding leaf may require only hive-dsl.result (ns doc); a malli require would make it a non-leaf"

    'hive-carto.artisan.action-algebra.commit/commit!
    "applies a patch to disk, appends to the action-log store and re-projects the KG"
    'hive-carto.artisan.action-algebra.commit/record-snapshot-action!
    "appends an ActionCommit to the action-log store and re-projects the KG"
    'hive-carto.artisan.action-algebra.commit/refresh-carto-kg!
    "re-scans files into the live carto KG under projection locks"
    'hive-carto.artisan.action-algebra.commit/reconcile-owed-files!
    "boot-time reconciler over the reprojection-owed store; re-scans files"
    'hive-carto.artisan.action-algebra.commit/reconcile-unreprojected-commits!
    "boot-time reconciler over the action-log store; re-scans files"
    'hive-carto.artisan.action-algebra.merge-apply/verify-merge!
    "dry-runs a patch on disk and reloads namespaces in the live image"
    'hive-carto.artisan.action-algebra.merge-apply/gate-merge!
    "an :auto merge dry-runs on disk through verify-merge!"
    'hive-carto.artisan.action-algebra.merge-apply/merge!
    "applies a merged patch to disk and advances a ref in the action-log store"}})
