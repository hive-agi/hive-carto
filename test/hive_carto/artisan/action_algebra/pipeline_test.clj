;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.pipeline-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.pipeline :as pipeline]))

(deftest rebound-symbols-ignore-guard-bindings
  (is (= '[job]
         (pipeline/rebound-symbols
          '[track    (build-track spec)
            rendered (render track)
            _        (non-empty rendered)
            job      (job/advance job)
            job      (job/complete job)
            _        (audit rendered)]))))

(deftest infer-coeffects-map-from-protocol-receivers
  (is (= {:reader     'reader
          :parser     'parser
          :translator 'translator
          :renderer   'renderer}
         (pipeline/infer-coeffects-map
          '(r/let-ok [text       (p.src/read-text reader source)
                      parsed     (p.sub/parse parser text format)
                      translated (p.tr/translate-batch translator (:cues parsed))
                      rendered   (p.sub/render-bytes renderer translated)]
             rendered)))))

(deftest coeffects-map-source-renders-reader-literal
  (is (= "{:reader reader\n :parser parser}"
         (pipeline/coeffects-map-source
          '(r/let-ok [text   (p.src/read-text reader source)
                      parsed (p.sub/parse parser text format)]
             parsed)))))

(deftest pipeline-stage-vector-preserves-order
  (is (= [{:stage-id :captioning.subtitle/read :fn 'read-subtitle-source}
          {:stage-id :captioning.subtitle/parse :fn 'parse-subtitle-source}
          {:stage-id :captioning.subtitle/render :fn 'render-subtitle-track}]
         (pipeline/pipeline-stage-vector
          "captioning.subtitle"
          [{:id :read :fn 'read-subtitle-source}
           {:id :parse :fn 'parse-subtitle-source}
           {:id :render :fn 'render-subtitle-track}]))))

(deftest pipeline-stage-vector-source-preserves-order
  (is (= "[(->JobStage :captioning.subtitle/read read-subtitle-source)\n (->JobStage :captioning.subtitle/parse parse-subtitle-source)]"
         (pipeline/pipeline-stage-vector-source
          "captioning.subtitle"
          [{:id :read :fn 'read-subtitle-source}
           {:id :parse :fn 'parse-subtitle-source}]))))

(deftest pipeline-stage-vector-rejects-duplicate-stage-ids
  (is (thrown-with-msg?
       clojure.lang.ExceptionInfo
       #"Duplicate stage ids"
       (pipeline/pipeline-stage-vector
        "captioning.subtitle"
        [{:id :read :fn 'read-subtitle-source}
         {:id :captioning.subtitle/read :fn 'read-subtitle-source-again}]))))

(deftest preserve-return-shape-reports-leaked-keys
  (is (= {:ok?    false
          :before #{:job :subtitle-track :rendered}
          :after  #{:job :subtitle-track :rendered :spec :asset}
          :leaked #{:spec :asset}}
         (pipeline/preserve-return-shape
          #{:job :subtitle-track :rendered}
          #{:job :subtitle-track :rendered :spec :asset}))))

(deftest preserve-return-shape-allows-same-shape
  (testing "exact and narrower result shapes are accepted"
    (is (true? (:ok? (pipeline/preserve-return-shape #{:job :rendered}
                                                     #{:job :rendered}))))
    (is (true? (:ok? (pipeline/preserve-return-shape #{:job :rendered}
                                                     #{:job}))))))