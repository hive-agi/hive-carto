(ns hive-carto.cartography.tools-metrics-test
  "`timed-command` returns its thunk's value, rethrows, and never fails on
   recording."
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.tools :as tools]))

(deftest timed-command-is-transparent
  (is (= {:content []} (tools/timed-command "search" (fn [] {:content []}))))
  (is (= {:isError true} (tools/timed-command "search" (fn [] {:isError true}))))
  (is (thrown? IllegalStateException
               (tools/timed-command "search" #(throw (IllegalStateException. "x"))))))
