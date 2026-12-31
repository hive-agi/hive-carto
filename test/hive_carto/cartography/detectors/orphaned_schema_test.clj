;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.orphaned-schema-test
  "Orphaned-schema detector: flags (m/=> subj …) whose subject has no defn.

   Isolated — cq/carto-search + cq/carto-definition are stubbed and the
   source file is an ephemeral tmp file, never a live scope."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.orphaned-schema :as osd]))

(def ^:private sample-src
  (str "(ns my.orph\n  (:require [malli.core :as m]))\n\n"
       "(defn alive [x] (inc x))\n\n"
       "(m/=> alive [:=> [:cat :int] :int])\n\n"
       "(m/=> ghost [:=> [:cat :int] :int])\n\n"
       "(m/=> remote [:=> [:cat :int] :int])\n"))

(defn- tmp-src! [content]
  (let [f (doto (java.io.File/createTempFile "orphaned-schema-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

;; ---------------------------------------------------------------------------
;; Pure helper unit tests (attached-schema additions)
;; ---------------------------------------------------------------------------

(deftest all-schemas-lists-every-subject
  (is (= ["alive" "ghost" "remote"] (mapv :subject (as/all-schemas sample-src)))))

(deftest defined-names-only-def-forms
  (testing "def-like NAME children only; m/=> and ns heads excluded"
    (is (= #{"alive"} (as/defined-names sample-src)))))

(deftest source-ns-reads-ns-form
  (is (= "my.orph" (as/source-ns sample-src))))

;; ---------------------------------------------------------------------------
;; Detector integration (KG stubbed)
;; ---------------------------------------------------------------------------

(deftest flags-only-unresolvable-subject
  (testing "ghost (no same-file defn, unresolved) is the sole orphan"
    (let [file (tmp-src! sample-src)]
      (with-redefs [cq/carto-search     (fn [_] [{:qn "my.orph/alive" :file file :line 4}])
                    cq/carto-definition (fn [{:keys [qn]}]
                                          (when (= qn "my.orph/remote") [{:qn qn}]))]
        (let [findings (osd/run-fn {:scope "orph-test"})]
          (is (= 1 (count findings)) "exactly one orphan")
          (let [f (first findings)]
            (is (= "my.orph/ghost" (:qn f)))
            (is (= "ghost" (:subject f)))
            (is (= file (:file f)))
            (is (number? (:line f)))
            (is (= 0.8 (:confidence f)))
            (is (re-find #"orphaned schema" (:reason f)))))))))

(deftest healthy-schema-in-scanless-file-not-flagged
  (testing "same-file defn suppresses orphan even when carto-definition is empty"
    (let [file (tmp-src! sample-src)]
      (with-redefs [cq/carto-search     (fn [_] [{:qn "my.orph/alive" :file file :line 4}])
                    cq/carto-definition (fn [_] [])]
        (let [subjects (into #{} (map :subject) (osd/run-fn {:scope "orph-test"}))]
          (is (contains? subjects "ghost"))
          (is (contains? subjects "remote") "remote unresolved everywhere -> orphan")
          (is (not (contains? subjects "alive")) "alive has same-file defn -> never orphan"))))))

(deftest blank-scope-yields-no-findings
  (is (= [] (osd/run-fn {:scope "   "})))
  (is (= [] (osd/run-fn {:scope nil}))))

(deftest registered-in-detector-registry
  (testing "loading the detector ns registers it under :orphaned-schema"
    (is (some? (core/get-detector :orphaned-schema)))
    (is (= "orphaned-schema" (:name (core/get-detector :orphaned-schema))))))
