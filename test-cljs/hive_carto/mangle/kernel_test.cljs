(ns hive-carto.mangle.kernel-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [hive-carto.mangle.kernel :as kernel]
            [hive-carto.mangle.kernel-fixtures :as fixtures]))

(deftest hmac-and-plan-match-the-jvm-pinned-values
  (testing "hive-cljs compiles the same CLJC contract and pinned bytes"
    (is (= "3041637bc2a655e2419e926163887bfd4f94862f915bf09c8032c17c49342bd3"
           fixtures/hmac-vector))
    (is (= :ready (:mangle/status fixtures/base-plan)))
    (is (= fixtures/base-plan (kernel/plan fixtures/base-request)))))
