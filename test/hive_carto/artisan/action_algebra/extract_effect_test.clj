;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.extract-effect-test
  "Pure-pipeline coverage for the extract-effect-to-boundary vertical (AAMCP-F3):
   plan lowers a 2-op patch (insert boundary form + replace pure body) and the
   inverse round-trips byte-exact (delete the boundary qn + restore old body).
   The literal-ctx contract (core ns docstring) lets the whole loop run with
   zero IO."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.artisan.action-algebra.action :as action]
            [hive-carto.artisan.action-algebra.core :as aac]
            [hive-carto.artisan.action-algebra.invert :as invert]))

;; ---------------------------------------------------------------------------
;; Builders
;; ---------------------------------------------------------------------------

(defn- extract-action [qn boundary-ns effects]
  {:adt/type :Action :adt/variant :action/extract-effect-to-boundary
   :qn qn :boundary-ns boundary-ns :effects (set effects)})

(defn- full-ctx
  "ctx with both proposed bodies + the resolved boundary file + pre-state,
   as resolve-ctx would assemble it for a live extract-effect plan."
  [qn old-body pure-body boundary-ns boundary-body boundary-file src-file]
  {:source   {qn old-body}
   :file-of  {qn src-file boundary-ns boundary-file}
   :proposed {qn pure-body boundary-ns boundary-body}})

(defn- ops [patch] (patch/flatten-patch patch))

(defn- op-of [patch variant]
  (first (filter #(= variant (:adt/variant %)) (ops patch))))

;; ---------------------------------------------------------------------------
;; compile-action: honest needs-source when a body is missing
;; ---------------------------------------------------------------------------

(deftest compile-needs-pure-body
  (testing "no :proposed pure body -> needs-source :proposed-pure-body"
    (let [action (extract-action "a.b/foo" "a.b.boundary" #{:io})
          res    (aac/compile-action action {:proposed {} :file-of {}})]
      (is (r/err? res))
      (is (= :proposed-pure-body (:need res))))))

(deftest compile-needs-boundary-body
  (testing "pure body present but no boundary body -> needs-source :boundary-body"
    (let [action (extract-action "a.b/foo" "a.b.boundary" #{:io})
          res    (aac/compile-action
                  action
                  {:proposed {"a.b/foo" "(defn foo [x] x)"}
                   :file-of  {"a.b/foo" "a/b.clj"}})]
      (is (r/err? res))
      (is (= :boundary-body (:need res)))
      (is (= "a.b.boundary" (:boundary-ns res))))))

;; ---------------------------------------------------------------------------
;; compile-action: complete 2-op patch with the resolved insert file
;; ---------------------------------------------------------------------------

(deftest compile-builds-insert-plus-replace
  (testing "both bodies present -> insert into resolved boundary file + replace qn"
    (let [action (extract-action "a.b/foo" "a.b.boundary" #{:io})
          ctx    (full-ctx "a.b/foo" "(defn foo [] (io!) 1)" "(defn foo [x] x)"
                           "a.b.boundary" "(defn foo-io [] (io!))"
                           "a/b/boundary.clj" "a/b.clj")
          res    (aac/compile-action action ctx)
          patch  (:ok res)
          ins    (op-of patch :patch/insert-form)
          repl   (op-of patch :patch/replace-form)]
      (is (r/ok? res))
      (is (= 2 (patch/patch-count patch)))
      (is (= "a/b/boundary.clj" (:file ins))
          "insert targets the RESOLVED boundary file, not the ns string")
      (is (= "(defn foo-io [] (io!))" (:body ins)))
      (is (= "a.b/foo" (:qn repl)))
      (is (= "(defn foo [x] x)" (:new-body repl))))))

(deftest compile-falls-back-to-ns-when-file-unresolved
  (testing "no :file-of entry for boundary-ns -> insert :file is the ns string"
    (let [action (extract-action "a.b/foo" "a.b.boundary" #{:io})
          ctx    {:proposed {"a.b/foo" "(defn foo [x] x)"
                             "a.b.boundary" "(defn foo-io [] (io!))"}
                  :file-of  {"a.b/foo" "a/b.clj"}}
          ins    (op-of (:ok (aac/compile-action action ctx)) :patch/insert-form)]
      (is (= "a.b.boundary" (:file ins))))))

;; ---------------------------------------------------------------------------
;; plan: law gate passes (no tiers => cannot prove inward flow), reversible
;; ---------------------------------------------------------------------------

(deftest plan-passes-and-is-reversible
  (testing "full plan: compiled, law-ok, byte-exact inverse"
    (let [action (extract-action "a.b/foo" "a.b.boundary" #{:io})
          ctx    (full-ctx "a.b/foo" "(defn foo [] (io!) 1)" "(defn foo [x] x)"
                           "a.b.boundary" "(defn foo-io [] (io!))"
                           "a/b/boundary.clj" "a/b.clj")
          res    (aac/plan action ctx)
          v      (:ok res)]
      (is (r/ok? res))
      (is (= :compiled (:patch-status v)))
      (is (get-in v [:law :ok?]) "no blocking law violation without tier facts")
      (is (= 2 (get-in v [:consequence :op-count])))
      (is (:reversible? v) "both ops invert from captured pre-state")
      (let [inv     (:inverse v)
            del     (op-of inv :patch/delete-form)
            repl    (op-of inv :patch/replace-form)]
        (is (= "a.b.boundary/foo-io" (:qn del))
            "insert inverts to delete keyed at boundary-ns/<def-name>")
        (is (= "a.b/foo" (:qn repl)))
        (is (= "(defn foo [] (io!) 1)" (:new-body repl))
            "replace inverts to restore the ORIGINAL effectful body")))))

;; ---------------------------------------------------------------------------
;; conformal-delta: typed addresses resolve to files only
;; ---------------------------------------------------------------------------

(deftest conformal-delta-resolves-addresses-before-rescan
  (testing "namespace addresses stay typed and resolve through :file-of"
    (let [act   (extract-action "a.b/foo" "a.b.boundary" #{:io})
          delta (aac/conformal-delta
                 act
                 {:file-of {"a.b/foo" "a/b.clj"
                            "a.b.boundary" "a/b/boundary.clj"
                            "c.d/caller" "c/d.clj"}
                  :callers {"a.b/foo" #{"c.d/caller"}}})]
      (is (= #{{:addr/kind :qn :value "a.b/foo"}
               {:addr/kind :ns :value "a.b.boundary"}
               {:addr/kind :qn :value "c.d/caller"}}
             (:touched-addresses delta)))
      (is (= #{"a/b.clj" "a/b/boundary.clj" "c/d.clj"}
             (:rescan-files delta)))
      (is (not (contains? (:rescan-files delta) "a.b.boundary"))))))

(deftest touched-files-is-file-only
  (testing "pre-resolution namespace targets do not masquerade as files"
    (is (= #{} (action/touched-files
                (extract-action "a.b/foo" "a.b.boundary" #{:io}))))
    (is (= #{"a/b/next.clj"}
           (action/touched-files
            {:adt/type :Action :adt/variant :action/move-form
             :qn "a.b/foo" :to-file "a/b/next.clj"})))))

(defspec unresolved-boundary-ns-never-enters-rescan-files 100
  (prop/for-all [bns (gen/elements ["a.b.boundary" "io.edge" "x.y.z"])
                 qn  (gen/elements ["a.b/foo" "x.y/run" "core/main"])]
    (let [act   (extract-action qn bns #{:io})
          delta (aac/conformal-delta act {:file-of {qn "src/owner.clj"}})]
      (and (= #{"src/owner.clj"} (:rescan-files delta))
           (not (contains? (:rescan-files delta) bns))))))

;; ---------------------------------------------------------------------------
;; Property: the inverse always restores the old body + deletes the boundary qn
;; ---------------------------------------------------------------------------

(defspec extract-inverse-restores-old-and-deletes-boundary 200
  (prop/for-all [ns-seg   (gen/elements ["a.b" "x.y.z" "core"])
                 nm       (gen/elements ["foo" "run" "thing"])
                 bnd-seg  (gen/elements ["a.b.io" "x.y.boundary" "edge"])
                 bnd-nm   (gen/elements ["foo-io" "do-it" "emit"])
                 body     (gen/elements ["1" "(+ 1 2)" "[:k]"])]
    (let [qn       (str ns-seg "/" nm)
          old-body (str "(defn " nm " [] (io!) " body ")")
          pure     (str "(defn " nm " [x] x)")
          bnd-body (str "(defn " bnd-nm " [] (io!))")
          action   (extract-action qn bnd-seg #{:io})
          ctx      (full-ctx qn old-body pure bnd-seg bnd-body
                             (str bnd-seg ".clj") (str ns-seg ".clj"))
          fwd      (:ok (aac/compile-action action ctx))
          inv-res  (invert/inverse-for action fwd ctx)
          inv-ops  (when (r/ok? inv-res) (ops (:patch (:ok inv-res))))
          del      (->> inv-ops (filter #(= :patch/delete-form (:adt/variant %))) first)
          repl     (->> inv-ops (filter #(= :patch/replace-form (:adt/variant %))) first)]
      (and (r/ok? inv-res)
           (= 2 (count inv-ops))
           (= (str bnd-seg "/" bnd-nm) (:qn del))
           (= qn (:qn repl))
           (= old-body (:new-body repl))))))
