;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.raw-splice-journal-test
  "A raw splice whose journal fails tells ONE story across its answer, the
   batch envelope and the operation facts (CARTO-APPLY-TIMEOUT-LIE, review
   round 2, finding 2), the landed-but-unjournaled write included.

   The journal is the `raw-splice/*journal!*` port, bound per test; facts are
   read through the observer registry; nothing is redefined."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-test.isolation :as iso]
            [hive-carto.carto-editing.operation-events :as ops]
            [hive-carto.cartography.handlers.multi.envelope :as envelope]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]
            [hive-carto.cartography.test-support.carto-isolation]
            [hive-carto.cartography.test-support.fact-sink :as fact-sink]
            [hive-carto.cartography.test-support.post-write :as pw]
            [hive-carto.cartography.test-support.raw-splice-source :as src]
            [hive-carto.carto-editing.post-write :as post-write]))

(use-fixtures
  :each
  (iso/with-isolations :carto)
  pw/with-post-write-store
  fact-sink/with-fact-sink)

(deftest a-journal-failure-that-restored-the-file-is-one-refusal
  (let [{:keys [file] :as source} (src/source-in-own-dir)]
    (try
      (let [answer (binding [raw-splice/*journal!*
                             (fn [& _] (throw (ex-info "store down" {})))]
                     (src/splice! file))
            data   (src/payload answer)]
        (testing "the answer: nothing landed"
          (is (false? (:ok? data)))
          (is (false? (:applied? data)))
          (is (false? (:journaled? data)))
          (is (true? (:rollback-ok? data)))
          (is (= src/malformed (slurp file))))
        (testing "the batch envelope and the timeline say the same"
          (is (false? (:ok? (envelope/decode answer))))
          (is (= [[ops/started-event nil nil]
                  [ops/failed-event
                   "raw-splice failed: Raw splice could not be journaled; pre-edit snapshot restored"
                   :failed]]
                 (fact-sink/drain!)))))
      (finally (src/discard! source)))))

(deftest a-landed-write-with-no-journal-is-not-ok-anywhere
  ;; Fails on c7dc92f: the answer said ok? true, the timeline said 'applied,
  ;; not indexed' and the batch envelope said failed. All three now say
  ;; failed, and name the landed, unjournaled write.
  (let [{:keys [dir file] :as source} (src/source-in-own-dir)]
    (try
      (let [answer (binding [raw-splice/*journal!*
                             (fn [& _]
                               ;; Take the directory away: the rollback cannot
                               ;; restore the pre-image, so the write stays.
                               (.delete (io/file file))
                               (.delete (io/file dir))
                               (throw (ex-info "store down" {})))]
                     (src/splice! file))
            data   (src/payload answer)]
        (testing "the answer"
          (is (false? (:ok? data)))
          (is (true? (:applied? data)))
          (is (false? (:journaled? data)))
          (is (false? (:rollback-ok? data)))
          (is (= "applied-unjournaled" (:write-outcome data)))
          (is (str/includes? (:next data) (str "check " file " before retrying"))))
        (testing "the batch envelope"
          (is (false? (:ok? (envelope/decode answer)))))
        (testing "the timeline"
          (is (= [[ops/started-event nil nil]
                  [ops/failed-event
                   "raw-splice failed: applied, not journaled; rollback failed"
                   :failed]]
                 (fact-sink/drain!)))))
      (finally (src/discard! source)))))

(deftest a-landed-write-with-no-journal-still-gets-its-index-pass
  ;; CARTO-RAW-SPLICE-UNJOURNALED-REINDEX: the bytes landed, so the index and
  ;; the KG must follow them even though no commit records the write. The
  ;; pass runs with no commit id (no owed marker to clear) and the answer
  ;; stays not ok.
  (let [{:keys [dir file] :as source} (src/source-in-own-dir)
        indexed     (atom [])
        reprojected (atom [])]
    (try
      (let [answer (binding [raw-splice/*journal!*
                             (fn [& _]
                               (.delete (io/file file))
                               (.delete (io/file dir))
                               (throw (ex-info "store down" {})))
                             post-write/*reindex-file!*
                             (fn [req] (swap! indexed conj req) (pw/index-stub req))
                             post-write/*reproject-kg!*
                             (fn [files scope]
                               (swap! reprojected conj [files scope])
                               (pw/reprojection-stub files scope))]
                     (src/splice! file))
            data   (src/payload answer)]
        (testing "the answer still refuses: no journal, no undo"
          (is (false? (:ok? data)))
          (is (true? (:applied? data)))
          (is (= "applied-unjournaled" (:write-outcome data))))
        (testing "the post-write pass ran over the landed file, both legs"
          (is (= [file] (map :file @indexed)))
          (is (= [[file]] (map first @reprojected))))
        (testing "the answer reports the pass, without a commit id"
          (is (nil? (:commit-id data)))
          (is (= "indexed" (get-in data [:unjournaled-index :reindex])))))
      (finally (src/discard! source)))))
