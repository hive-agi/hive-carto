;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.inline-lowering-test
  "AAMCP-F2b: lowering :action/inline-form through the algebra. The carto
   inline patch is injected as :lowered (resolve-ctx pre-builds it, an effect);
   `core` compiles + canonicalises it purely. inline-form has no action-level
   inverse — its undo is the snapshot patch: re-insert the deleted def and
   restore every rewritten caller from captured pre-state. Literal ctx, zero IO."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.artisan.action-algebra.core :as aac]))

(defn- inline-action [qn] {:adt/type :Action :adt/variant :action/inline-form :qn qn})

(defn- rf [qn body] (patch/carto-patch :patch/replace-form {:qn qn :new-body body}))
(defn- df [qn]      (patch/carto-patch :patch/delete-form {:qn qn}))

;; the inline patch resolve-ctx would pre-build for inlining a.b/helper:
;; rewrite the one caller, then delete the def.
(def ^:private lowered-patch
  (patch/concat-patch (rf "a.b/uses" "(defn uses [] (let [x 1] (* x x)))")
                      (df "a.b/helper")))

(def ^:private inline-ctx
  {:lowered {"a.b/helper" lowered-patch}
   :source  {"a.b/helper" "(defn helper [x] (* x x))"
             "a.b/uses"   "(defn uses [] (helper 1))"}
   :file-of {"a.b/helper" "a/b.clj" "a.b/uses" "a/b.clj"}})

(deftest compile-lowers-injected-inline-patch
  (testing "compile-action returns the canonicalised :lowered inline patch"
    (let [res (aac/compile-action (inline-action "a.b/helper") inline-ctx)]
      (is (r/ok? res))
      (is (= #{:patch/replace-form :patch/delete-form}
             (set (map :adt/variant (patch/flatten-patch (:ok res)))))))))

(deftest compile-defers-when-not-lowered
  (testing "no :lowered (recipe refused / unresolved) -> honest needs-source"
    (let [res (aac/compile-action (inline-action "a.b/helper") {})]
      (is (r/err? res))
      (is (= :caller-rewrites (:need res)))
      (is (= :carto/inline-form (:recipe res))))))

(deftest plan-inline-is-reversible-via-snapshot
  (testing "inline has no action-inverse, but the snapshot patch undoes it:
            re-insert the def + restore the caller body"
    (let [v (:ok (aac/plan (inline-action "a.b/helper") inline-ctx))]
      (is (= :compiled (:patch-status v)))
      (is (nil? (:inverse-action v)) "inline has no reverse-Action")
      (is (= :snapshot-patch (:inverse-kind v)))
      (is (:reversible? v) "delete inverts to insert (def re-created), replace to restore")
      (let [inv (patch/flatten-patch (:inverse v))
            ins (first (filter #(= :patch/insert-form (:adt/variant %)) inv))
            rep (first (filter #(= :patch/replace-form (:adt/variant %)) inv))]
        (is (= "(defn helper [x] (* x x))" (:body ins))
            "the deleted definition is re-inserted from captured pre-state")
        (is (= "a.b/uses" (:qn rep)))
        (is (= "(defn uses [] (helper 1))" (:new-body rep))
            "the rewritten caller is restored to its pre-inline body")))))
