(ns hive-carto.cartography.tidy-wiring-test
  "Verifies the `tidy` command is wired into the carto tool: handler
   registered, :keep param in the derived MCP inputSchema, and command
   routing reaches the handler."
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.cartography.op-schemas :as op-schemas]))

(deftest tidy-handler-registered
  (is (contains? @#'tools/handlers "tidy")
      "tidy is in the handlers dispatch map"))

(deftest tidy-keep-param-in-input-properties
  (let [props (op-schemas/input-properties)]
    (is (contains? props :keep)
        ":keep param reaches the MCP inputSchema union")
    (is (some? (:file props)) ":file is present")))

(deftest tidy-schema-registered
  (is (contains? op-schemas/schemas :carto/tidy-args)))

(deftest tidy-routes-to-handler
  ;; A bare tidy call (no file) must reach handle-tidy and return its guard
  ;; error — proving the command resolves and dispatches.
  (let [res (tools/handle-codebase-map {:command "tidy" :scope "hive-carto"})
        text (:text res)]
    (is (string? text))
    (is (str/includes? (str text) "file")
        "tidy handler's blank-file guard fired")))

(deftest tidy-in-help
  (let [res  (tools/handle-codebase-map {:command "help"})
        text (:text res)]
    (is (str/includes? (str text) "tidy"))))
