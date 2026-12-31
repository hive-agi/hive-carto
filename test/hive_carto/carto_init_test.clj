;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-init-test
  "Regression: the `code` schema-extension (code-schema-ext) must EXCLUDE every
   FOSS code-tool core param regardless of key type. carto's op-schema props are
   keyword-keyed while the code tool's core params are string-keyed, so a
   string-only denylist silently leaked 11 keyword duplicates onto the wire
."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-init]))

(def ^:private code-schema-ext
  (deref (resolve 'hive-carto.carto-init/code-schema-ext)))

(def ^:private foss-core-names
  #{"command" "code" "symbol" "prefix" "pattern" "mode" "session_name" "name"
    "port" "host" "timeout" "project_dir" "repl_type" "file_path" "line"
    "template" "file" "path" "namespace" "function" "query" "depth" "limit"})

(deftest code-schema-ext-excludes-all-foss-core-params
  (testing "no FOSS code-tool core param leaks into the carto schema extension,
            whether carto keyed it as a string or a keyword"
    (let [leaked (filter #(contains? foss-core-names (name %))
                         (keys code-schema-ext))]
      (is (empty? leaked)
          (str "these FOSS-core params leaked into code-schema-ext and would "
               "collide/corrupt on the wire: " (vec leaked))))))

(deftest code-schema-ext-keeps-carto-specific-params
  (testing "carto-only params (not FOSS core) survive the denylist"
    (is (contains? code-schema-ext "timeout-ms")
        "carto's own timeout-ms is retained")
    (is (pos? (count code-schema-ext))
        "the extension still contributes carto params")))
