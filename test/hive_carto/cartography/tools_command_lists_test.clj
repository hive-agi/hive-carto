;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.tools-command-lists-test
  "The carto tool advertises its command set in two places a client reads:
   the MCP tool-schema :enum (what a validating client will let through)
   and the `help` listing (what an agent discovers). Both are DERIVED from
   the handler table; these assertions are what keeps them derived.

   Pure - no store, no fixture. It runs on a cold classpath, which is the
   point: schema/handler drift must be caught where nothing else runs."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.command-resolve :as cmd-resolve]
            [hive-carto.cartography.tools :as tools]))

(deftest command-lists-are-single-sourced
  (testing "a command cannot be advertised in one list and missing from another"
    (let [names   @#'tools/command-names
          enum    (get-in tools/tool-def [:inputSchema :properties "command" :enum])
          payload @#'tools/help-payload]
      (is (= (set names) (set enum))
          "tool-schema :enum is derived, not hand-maintained")
      (is (= (set names) (set (:commands payload)))
          "help listing is derived, not hand-maintained")
      (is (= (into #{"describe" "help"} (keys @#'tools/handlers)) (set names))
          "names = handler keys + the two commands resolved before the lookup")
      (is (empty? (:undocumented payload))
          "every advertised command carries :usage prose"))))

(deftest every-advertised-command-resolves
  (testing "each advertised name reaches a handler through the resolver"
    (doseq [c @#'tools/command-names
            :when (not (#{"describe" "help"} c))]
      (is (some? (cmd-resolve/resolve-key @#'tools/handler-index c))
          (str "advertised command '" c "' resolves to a handler")))))
