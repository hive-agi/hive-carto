(ns hive-carto.cartography.command-resolve-test
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.command-resolve :as cr]))

(def sample-keys
  ["auto" "scan" "write-form" "read-form" "ns-edit"
   "carto_definition" "carto_search" "carto_multi_search"
   "action_plan" "action_head" "refactor-tx"])

(deftest normalize-cmd-test
  (is (= ["write" "form"] (cr/normalize-cmd "write-form")))
  (is (= ["write" "form"] (cr/normalize-cmd "write_form")))
  (is (= ["write" "form"] (cr/normalize-cmd "write form")))
  (is (= ["write" "form"] (cr/normalize-cmd "  WRITE   form ")))
  (is (= ["carto" "definition"] (cr/normalize-cmd "carto_definition")))
  (is (= [] (cr/normalize-cmd nil)))
  (is (= [] (cr/normalize-cmd ""))))

(deftest resolve-separator-insensitive
  (let [idx (cr/build-index sample-keys)]
    (doseq [s ["write-form" "write_form" "write form" "WRITE FORM"]]
      (is (= "write-form" (cr/resolve-key idx s)) s))
    (doseq [s ["carto_definition" "carto-definition" "carto definition"]]
      (is (= "carto_definition" (cr/resolve-key idx s)) s))))

(deftest resolve-prefix-tolerant
  (let [idx (cr/build-index sample-keys)]
    (is (= "write-form" (cr/resolve-key idx "carto write form")))
    (is (= "write-form" (cr/resolve-key idx "carto_write_form")))
    (is (= "carto_definition" (cr/resolve-key idx "definition")))
    (is (= "carto_search" (cr/resolve-key idx "search")))
    (is (= "action_plan" (cr/resolve-key idx "plan")))
    (is (= "action_head" (cr/resolve-key idx "head")))))

(deftest exact-wins-over-fallback
  (let [idx (cr/build-index ["scan" "carto_search" "search"])]
    (is (= "search" (cr/resolve-key idx "search")))
    (is (= "carto_search" (cr/resolve-key idx "carto search")))))

(deftest unknown-returns-nil
  (let [idx (cr/build-index sample-keys)]
    (is (nil? (cr/resolve-key idx "no-such-command")))
    (is (nil? (cr/resolve-key idx "")))
    (is (nil? (cr/resolve-key idx nil)))))

(deftest collision-detected
  (is (thrown? clojure.lang.ExceptionInfo
        (cr/build-index ["write-form" "write_form"]))))

(deftest real-handlers-no-collision
  (let [handlers @(requiring-resolve (quote hive-carto.cartography.tools/handlers))]
    (is (map? (cr/build-index (keys handlers))))))
