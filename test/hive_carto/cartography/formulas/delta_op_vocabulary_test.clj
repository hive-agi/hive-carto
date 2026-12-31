;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.delta-op-vocabulary-test
  "The BlueprintDelta op vocabulary: how an op NAMES the thing it edits, and
   which intents exist.

   Every op used to address a whole top-level form by `:qn`, which cannot
   reach a form that HAS no qn (a `m/=>` satellite) and had no way to say
   `delete`. Both gaps are closed by adopting the CartoPatch kernel's own
   address vocabulary rather than inventing a parallel one:

   - an optional `:at {:line :col}` on an op lowers to the kernel's
     `:target/file-position`, with `:qn` demoted to a provenance ANCHOR
   - `:delete-form` is a distinct INTENT, not a rewrite to empty source, so
     the certificate gate and a human reviewer can both see it

   Contracts pinned here:
   - an op with no `:at` lowers exactly as before — `:target` absent
   - an op with `:at` carries the anchor qn INTO the position target
   - `:delete-form` is a delta op and is NOT a greenfield op: a construction
     formula can never delete
   - a delete is never greenfield-additive"
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as kp]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.formulas.schema]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

(defn- op-valid?
  ([op] (op-valid? :hive.formula/delta-op op))
  ([schema op] (m/validate (reg/schema schema) op)))

(def ^:private rewrite-op
  {:op :rewrite-form :qn "acme.svc/handle" :file "src/acme/svc.clj"
   :source "(defn handle [x] x)"})

(def ^:private delete-op
  {:op :delete-form :qn "acme.svc/unused" :file "src/acme/svc.clj"})

(defn- delta-of
  [ops]
  {:formula           :test
   :mode              :brownfield
   :bindings          {}
   :ops               (vec ops)
   :allowed-new-edges []
   :obligation-audit  {:allowed #{} :rejected #{}}})

;; =============================================================================
;; v1 — the address
;; =============================================================================

(deftest an-address-is-one-based-and-closed
  (is (op-valid? :hive.formula/at {:line 1 :col 1}))
  (is (op-valid? :hive.formula/at {:line 412 :col 3}))
  (testing "a zero or negative coordinate is not a position"
    (is (not (op-valid? :hive.formula/at {:line 0 :col 1})))
    (is (not (op-valid? :hive.formula/at {:line 1 :col 0}))))
  (testing "both coordinates are required and nothing else is allowed"
    (is (not (op-valid? :hive.formula/at {:line 1})))
    (is (not (op-valid? :hive.formula/at {:col 1})))
    (is (not (op-valid? :hive.formula/at {:line 1 :col 1 :file "src/a.clj"})))))

(deftest the-address-is-optional-on-a-rewrite
  (is (op-valid? rewrite-op))
  (is (op-valid? (assoc rewrite-op :at {:line 12 :col 1}))))

;; =============================================================================
;; v2 — lowering to the kernel
;; =============================================================================

(deftest a-qn-addressed-rewrite-lowers-exactly-as-before
  (let [p (emit/op->patch rewrite-op)]
    (is (= :patch/replace-form (:adt/variant p)))
    (is (= "acme.svc/handle" (:qn p)))
    (is (= "(defn handle [x] x)" (:new-body p)))
    (is (nil? (:target p))
        "no :at means no positional target — the qn addresses")))

(deftest a-point-addressed-rewrite-carries-the-qn-as-anchor
  (let [p (emit/op->patch (assoc rewrite-op :at {:line 12 :col 3}))
        t (:target p)]
    (is (= :patch/replace-form (:adt/variant p)))
    (is (= :target/file-position (:adt/variant t)))
    (is (= {:file "src/acme/svc.clj" :line 12 :col 3} (select-keys t [:file :line :col])))
    (testing "the qn rides along as provenance, not as the address"
      (is (= "acme.svc/handle" (:qn t))))))

(deftest a-delete-lowers-to-the-kernels-delete
  (let [p (emit/op->patch delete-op)]
    (is (= :patch/delete-form (:adt/variant p)))
    (is (= "acme.svc/unused" (:qn p)))
    (is (nil? (:target p))))
  (testing "and takes a position too, for a form with no qn of its own"
    (is (= :target/file-position
           (:adt/variant (:target (emit/op->patch (assoc delete-op :at {:line 40 :col 1}))))))))

;; =============================================================================
;; v3 — intent is visible, and gated
;; =============================================================================

(deftest a-construction-formula-can-never-delete
  (is (op-valid? delete-op))
  (is (not (op-valid? :hive.formula/greenfield-op delete-op))
      "greenfield is additive by construction — deletion is not expressible there")
  (testing "the additive ops stay greenfield-expressible"
    (is (op-valid? :hive.formula/greenfield-op
                   {:op :add-require :file "src/a.clj" :ns "acme.b"}))
    (is (op-valid? :hive.formula/greenfield-op {:op :noop :slot :x :reason :nothing-to-do}))))

(deftest a-delete-is-not-additive
  (is (not (emit/greenfield-additive? (emit/op->patch delete-op))))
  (testing "a rewrite is not additive either — only creation and requires are"
    (is (not (emit/greenfield-additive? (emit/op->patch rewrite-op))))
    (is (emit/greenfield-additive?
         (emit/op->patch {:op :add-require :file "src/a.clj" :ns "acme.b"})))))

;; =============================================================================
;; v4 — a whole delta round-trips
;; =============================================================================

(deftest a-delta-may-mix-point-rewrites-and-deletes
  (let [res (emit/delta->patch
             (delta-of [(assoc rewrite-op :at {:line 12 :col 1}) delete-op]))]
    (is (r/ok? res) (pr-str (:error res)))
    (is (= [:patch/replace-form :patch/delete-form]
           (mapv :adt/variant (kp/flatten-patch (:ok res)))))))

(deftest an-unknown-op-still-fails-loud
  (let [res (emit/delta->patch (delta-of [{:op :teleport-form :qn "a/b"}]))]
    (is (r/err? res))))
