;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.extract-ns-orphan-alias-test
  "CARTO-EXTRACT-NS-ORPHAN-ALIAS.

   extract-namespace under :alias-mode :def-private used to leave one
   forwarding alias per moved form with no use-check. An alias is now emitted
   only when (a) a form remaining in the source file references it, or (b) a
   caller outside the moved set still references the old qn — and the
   handler's orphaned-re-export waiver is derived from the SAME alias-def ops."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.carto.plan.alias :as plan-alias]
            [hive-carto.carto-editing.composites :as composites]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.cartography.handlers.composites :as handlers]))

(def ^:private source
  (str "(ns test.ns\n  (:require [clojure.string :as str]))\n\n"
       "(declare foo)\n\n"
       "(defn- foo\n  [x]\n  (str/upper-case x))\n\n"
       "(defn- bar\n  [x y]\n  (+ x y))\n\n"
       "(defn lonely\n  [x]\n  (bar x 2))\n\n"
       "(defn public-fn\n  [x]\n  (foo x))\n"))

(def ^:dynamic *dir* nil)
(def ^:dynamic *file* nil)

(use-fixtures :each
  (fn [f]
    (let [dir  (doto (java.io.File/createTempFile "orphan-alias" "") (.delete) (.mkdirs))
          file (io/file dir "test" "ns.clj")]
      (.mkdirs (.getParentFile file))
      (spit file source)
      (try
        (binding [*dir* (.getAbsolutePath dir) *file* (.getAbsolutePath file)]
          (f))
        (finally
          (doseq [x (reverse (file-seq dir))] (.delete x)))))))

(defn- extract [qns callers]
  (composites/extract-namespace
   {:source-qns  qns
    :target-ns   "test.ns.extracted"
    :target-file (str *dir* "/test/ns/extracted.clj")
    :source-file *file*
    :visibility  :public
    :alias-mode  :def-private
    :scope       "test-project"
    ;; lonely calls bar; extracting lonely alone is a deliberate split here.
    :skip-cluster-dep-guard? true
    :qn->callers callers}))

(defn- ops-of [p variant]
  (filter #(= variant (:adt/variant %)) (patch/flatten-patch p)))

(defn- alias-names [p] (set (map :name (ops-of p :patch/alias-def))))

;; ---------------------------------------------------------------------------
;; The recipe
;; ---------------------------------------------------------------------------

(deftest unused-alias-is-not-emitted
  (testing "a moved form nobody references leaves no forwarding alias"
    (let [p (extract ["test.ns/lonely" "test.ns/bar"]
                     {"test.ns/lonely" [] "test.ns/bar" ["test.ns/lonely"]})]
      (is (not (contains? p :error)))
      (is (= #{} (alias-names p))
          "lonely: no caller; bar: only called from inside the moved set")
      (is (empty? (filter #(= *file* (:file %)) (ops-of p :patch/insert-declare)))
          "no source declare either — only the target's"))))

(deftest alias-kept-when-a-remaining-form-references-it
  (let [p (extract ["test.ns/foo"] {"test.ns/foo" []})]
    (is (= #{"foo"} (alias-names p))
        "public-fn stays in the source file and calls foo bare")))

(deftest alias-kept-when-an-outside-caller-references-it
  (let [p (extract ["test.ns/lonely"] {"test.ns/lonely" ["other.ns/user"]})]
    (is (= #{"lonely"} (alias-names p)))))

(deftest alias-kept-when-the-index-does-not-know-the-qn
  (testing "absent from the callers map = unknown, so the alias is kept"
    (let [p (extract ["test.ns/lonely"] {})]
      (is (= #{"lonely"} (alias-names p))))))

(deftest mixed-cluster-keeps-only-the-used-aliases
  (let [p (extract ["test.ns/foo" "test.ns/lonely" "test.ns/bar"]
                   {"test.ns/foo" [] "test.ns/lonely" [] "test.ns/bar" ["test.ns/lonely"]})
        declares (ops-of p :patch/insert-declare)
        source-declare (first (filter #(= *file* (:file %)) declares))]
    (is (= #{"foo"} (alias-names p)))
    (is (= ["foo"] (:names source-declare))
        "the source declare lists only the aliased names")))

;; ---------------------------------------------------------------------------
;; The predicate
;; ---------------------------------------------------------------------------

(deftest remaining-bare-refs-skips-moved-forms-ns-and-declare
  (let [refs (plan-alias/remaining-bare-refs source #{"foo" "bar"} [#{:clj}])]
    (is (contains? refs "foo") "public-fn's body")
    (is (contains? refs "bar") "lonely's body")
    (is (not (contains? refs "upper-case")) "qualified refs are not bare"))
  (let [refs (plan-alias/remaining-bare-refs source #{"lonely" "bar" "public-fn"} [#{:clj}])]
    (is (not (contains? refs "bar"))
        "bar is referenced only by moved forms and the moved def itself"))
  (is (= #{} (plan-alias/remaining-bare-refs nil #{} [#{:clj}]))))

(deftest alias-needed-truth-table
  (let [rf    {:qn "a/f"}
        moved #{"a/f" "a/g"}]
    (is (true?  (plan-alias/alias-needed? rf moved #{} nil)) "unknown -> keep")
    (is (false? (plan-alias/alias-needed? rf moved #{} [])))
    (is (false? (plan-alias/alias-needed? rf moved #{} ["a/g"])) "moved caller")
    (is (true?  (plan-alias/alias-needed? rf moved #{} ["b/h"])) "outside caller")
    (is (true?  (plan-alias/alias-needed? rf moved #{"f"} [])) "remaining ref")))

;; ---------------------------------------------------------------------------
;; The coupled waiver
;; ---------------------------------------------------------------------------

(deftest reexport-waiver-derives-from-the-emitted-aliases
  (let [reexports #'handlers/extract-alias-reexports
        qns ["test.ns/foo" "test.ns/lonely" "test.ns/bar"]
        p   (extract qns {"test.ns/foo" [] "test.ns/lonely" [] "test.ns/bar" ["test.ns/lonely"]})]
    (is (= ["test.ns/foo"] (reexports qns :def-private p))
        "only the minted alias is waived")
    (is (nil? (reexports qns :none p)))))
