;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.keystone-reportable-test
  "Which keystone candidates reach the caller."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.core :as core]
            [hive-carto.cartography.detectors.keystone :as keystone]))

(def ^:private candidates
  [{:qn "a/hub"     :file "/r/src/a.clj"          :reverse-impact-size 12}
   {:qn "a/leaf"    :file "/r/src/a.clj"          :reverse-impact-size 0}
   {:qn "a-test/t"  :file "/r/test/a_test.clj"    :reverse-impact-size 0}
   {:qn "a-test/fx" :file "/r/test/a_test.clj"    :reverse-impact-size 3}
   {:qn "b/rec"     :file "/r/src/b.clj"}])

(deftest drops-uncalled-and-test-forms
  (is (= ["a/hub"] (mapv :qn (keystone/reportable candidates false)))))

(deftest keeps-called-test-forms-on-request
  (testing "an uncalled form is never a keystone, even with tests included"
    (is (= ["a/hub" "a-test/fx"]
           (mapv :qn (keystone/reportable candidates true))))))

(deftest test-source-predicate
  (is (core/test-source? "/r/test/x.clj"))
  (is (core/test-source? "/r/dev/x_test.cljc"))
  (is (not (core/test-source? "/r/src/x.clj")))
  (is (not (core/test-source? nil))))
