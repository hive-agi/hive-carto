(ns hive-carto.cartography.handlers.carto-qn-gate-test
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.kg-queries :as kq]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(deftest qn-ops-gate-malformed-args
  (testing "non-string :qn is rejected by the :carto/qn-args gate for every qn-op"
    (doseq [h [kq/handle-carto-definition kq/handle-carto-callers
               kq/handle-carto-callees kq/handle-carto-implements]]
      (let [b (body (h {:qn 42}))]
        (is (re-find #"Invalid" (:error b)))
        (is (re-find #"should be a string" (:error b))))))
  (testing "blank qn still hits the handler's own guard (gate stays permissive)"
    (is (re-find #"carto_definition takes `qn`" (:error (body (kq/handle-carto-definition {})))))
    (is (re-find #"Provide 'qn'" (:error (body (kq/handle-carto-callers {:function nil})))))))
