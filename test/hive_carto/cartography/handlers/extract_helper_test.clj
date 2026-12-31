;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.extract-helper-test
  (:require [clojure.test :refer [deftest is]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.extract-helper :as extract]
            [hive-carto.cartography.handlers.extract-helper :as handler]))

(deftest command-defaults-to-preview-but-mode-can-authorize-apply
  (let [seen (atom [])]
    (with-redefs [extract/apply! (fn [params]
                                   (swap! seen conj params)
                                   (r/ok {:preview? (:preview? params)}))]
      (handler/handle-extract-helper {:scope "/tmp"})
      (handler/handle-extract-helper {:scope "/tmp" :mode :apply})
      (is (true? (:preview? (first @seen))))
      (is (= :apply (:mode (second @seen))))
      (is (nil? (:preview? (second @seen)))))))
