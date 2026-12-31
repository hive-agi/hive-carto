;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.foreign-tx-imports-test
  "`:edit-imports`, the one transaction op addressed by FILE.

   A dependency header is not a declaration: no qn names it and no extent
   locates it. These cases hold the normalisation and the refusals, and pin
   the ORDER, which is the part that matters — the header op has to see the
   content the declaration ops produced, because it is the op that answers
   what they orphaned."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.foreign-tx :as ftx]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.stub-tier :as stub]))

;; =============================================================================
;; Normalisation
;; =============================================================================

(deftest an-import-op-is-addressed-by-file-and-carries-ImportOps
  (let [op (ftx/normalize-op {:op :edit-imports :file "/a/b.toy"
                              :imports {:remove ["x"] :add ["y"]}})]
    (is (= :edit-imports (:op op)))
    (is (= "/a/b.toy" (:file op)))
    (is (= {:remove ["x"] :add ["y"]} (:imports op)))
    (is (nil? (:qn op)) "a header has no qn")))

(deftest the-flat-spelling-is-folded-into-imports
  (testing ":remove/:add at the top level mean the same as under :imports"
    (is (= {:remove ["x"] :add ["y"]}
           (:imports (ftx/normalize-op {:op :edit-imports :file "/a/b.toy"
                                        :remove ["x"] :add ["y"]}))))))

(deftest an-import-op-with-nothing-to-do-normalizes-to-the-identity
  (is (= {} (:imports (ftx/normalize-op {:op :edit-imports :file "/a/b.toy"})))))

;; =============================================================================
;; Refusals
;; =============================================================================

(defn- refuse [ops] (:reason (ftx/validate-ops (mapv ftx/normalize-op ops))))

(deftest an-import-op-without-a-file-is-refused-by-name
  (is (= :missing-file (refuse [{:op :edit-imports :imports {:remove ["x"]}}]))))

(deftest a-shape-that-is-not-ImportOps-is-refused-by-name
  (is (= :bad-import-ops
         (refuse [{:op :edit-imports :file "/a/b.toy" :imports {:nope ["x"]}}])))
  (is (= :bad-import-ops
         (refuse [{:op :edit-imports :file "/a/b.toy" :imports {:remove [""]}}]))))

(deftest two-header-edits-on-one-file-are-refused
  (testing "one header is edited once, with both :remove and :add"
    (is (= :duplicate-target
           (refuse [{:op :edit-imports :file "/a/b.toy" :imports {:remove ["x"]}}
                    {:op :edit-imports :file "/a/b.toy" :imports {:add ["y"]}}])))))

(deftest an-import-op-does-not-collide-with-a-declaration-op-on-the-same-file
  (testing "the duplicate check reads qns, and a header op has none"
    (is (nil? (refuse [{:op :write-form :qn "a/b" :new-body "decl b end"}
                       {:op :edit-imports :file "/a/b.toy" :imports {:remove ["x"]}}])))))

(deftest a-valid-import-op-passes-validation
  (is (nil? (refuse [{:op :edit-imports :file "/a/b.toy" :imports {:remove ["x"]}}])))
  (is (nil? (refuse [{:op :edit-imports :file "/a/b.toy"}]))))

;; =============================================================================
;; The port
;; =============================================================================

(deftest a-tier-that-cannot-edit-imports-refuses-rather-than-throwing
  (testing "the toy tier claims no :imports role at all"
    (let [r (ports/edit-imports (stub/toy-tier) "package x\n" {:remove ["y"]})]
      (is (= :no-imports-entry (:reason r)))
      (is (re-find #"does not edit imports" (:error r)))
      (is (re-find #":toy" (:error r)) "and it names which tier could not"))))

;; =============================================================================
;; An imports-only transaction
;; =============================================================================
;;
;; The case with NO declaration op at all. Every other op resolves a qn to a
;; target, and the tier used to be read from those targets, so a transaction
;; whose only op addresses a file had nothing to read a tier from: it reported
;; :no-targets and fell through to the CLOJURE path without saying so. Silence
;; is the defect here, not the refusal.

(deftest a-tier-can-come-from-an-op-that-resolves-to-no-target
  (testing "with no targets, the tier is whatever the file-addressed ops claim"
    (is (= :toy (ports/language (ftx/one-tier {} [(stub/toy-tier)])))))
  (testing "and with neither, it is still a refusal rather than a nil tier"
    (is (= :no-targets (:reason (ftx/one-tier {} nil))))
    (is (= :no-targets (:reason (ftx/one-tier {}))))))

(deftest an-imports-only-plan-gets-past-tier-resolution
  (let [ops [(ftx/normalize-op {:op :edit-imports :file "/a/b.toy"
                                :imports {:remove ["x"]}})]
        src {"/a/b.toy" "package x\n"}]
    (testing "the 3-arity still derives from targets, and so still refuses"
      (is (= :no-targets (:reason (ftx/plan-tx ops {} src)))))
    (testing "the 4-arity takes the caller's tier and reaches the header verb"
      (let [r (ftx/plan-tx ops {} src (stub/toy-tier))]
        (is (= :no-imports-entry (:reason r))
            "the toy tier declines the ROLE, which is a different refusal than
             never having been asked -- reaching it is the proof of routing")))))

(deftest a-mixed-tier-transaction-is-still-refused-when-the-tier-comes-from-a-file
  (testing "the one-language rule does not weaken because a tier arrived by file"
    (let [other (reify ports/ILangDialect
                  (language [_] :other)
                  (claims-extension? [_ _] false))
          r     (ftx/one-tier {} [(stub/toy-tier) other])]
      (is (= :mixed-tiers (:reason r)))
      (is (re-find #"one language" (:error r))))))
