;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.tools-e2e-test
  "L4 end-to-end contract for the carto MCP boundary `handle-codebase-map`
.

   Exercises the FULL dispatch path through the single public entrypoint —
   normalize-params -> command-resolve -> handler -> MCP {:type :text} envelope —
   asserting the boundary's load-bearing behaviors without depending on specific
   store contents:
     * help -> command listing (success)
     * unknown command -> error envelope
     * an index command without scope -> refuses (never silently targets cwd)
     * separator-insensitive command resolution
     * a real read (datalog) dispatches through the gate to a success envelope"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.tools :as tools]
            [hive-test.isolation :as iso]
            [hive-carto.cartography.test-support.carto-isolation :as cis]
            [hive-carto.cartography.handlers.common :as common]))

(use-fixtures :each (iso/with-isolations :carto))

(defn- text [m] (str (:text m)))
(defn- err? [m] (str/starts-with? (text m) "{\"error\""))
(defn- envelope? [m] (and (map? m) (contains? m :type) (contains? m :text)))

(deftest help-returns-command-listing
  (let [r (tools/handle-codebase-map {:command "help"})]
    (is (envelope? r) "MCP {:type :text} envelope")
    (is (not (err? r)))
    (is (str/includes? (text r) "commands"))))

(deftest unknown-command-is-error-envelope
  (let [r (tools/handle-codebase-map {:command "no-such-cmd-xyz"})]
    (is (envelope? r))
    (is (err? r))
    (is (str/includes? (text r) "Unknown command"))))

(deftest index-command-without-scope-refuses
  (testing "scan refuses to silently target the MCP server's working directory"
    (let [r (tools/handle-codebase-map {:command "scan"})]
      (is (err? r))
      (is (str/includes? (text r) "refusing to index")))))

(deftest separator-insensitive-dispatch
  (testing "read-form / read_form / 'read form' all resolve (none is Unknown)"
    (doseq [c ["read-form" "read_form" "read form"]]
      (let [r (tools/handle-codebase-map {:command c})]
        (is (not (str/includes? (text r) "Unknown command"))
            (str "'" c "' resolves to a handler"))))))

(deftest insert-boundary-refuses-form-text-and-unknown-parameters
  (let [file (doto (java.io.File/createTempFile "carto-insert-boundary-" ".clj")
               .deleteOnExit)
        scope (.getAbsolutePath (.getParentFile file))]
    (spit file "(ns example.core)\n(defn alpha [] 1)\n")
    (let [base {:command "insert-form" :file (.getAbsolutePath file)
                :new-body "(def beta 2)" :scope scope}
          form-text (tools/handle-codebase-map
                     (assoc base :after "(defn alpha [] 1)"))
          typo (tools/handle-codebase-map
                (assoc base :after_qn "example.core/alpha"))
          valid (tools/handle-codebase-map
                 (assoc base :qn "example.core/alpha" :position "before"
                        :preview? true))]
      (is (str/includes? (text form-text) "qualified name like ns") (text form-text))
      (is (str/includes? (text typo) "did you mean `after`"))
      (is (= 2 (:insert-line (common/result-payload valid)))
          (text valid))
      (is (= "(ns example.core)\n(defn alpha [] 1)\n" (slurp file))))))

(deftest transport-params-never-reach-a-handler
  ;; CARTO-FORMULA-PARAMS: the MCP boundary injects
  ;; caller identity, caller cwd and the resolved command token into EVERY
  ;; request. A command whose parameter set is CLOSED refused all of them and
  ;; was unreachable for any argument set. They are dropped once here, so no
  ;; command has to declare the transport keys itself.
  (let [handlers-var (requiring-resolve 'hive-carto.cartography.tools/handlers)
        seen (atom ::unset)
        spy  (fn [params] (reset! seen params) {:type :text :text "{}"})]
    (with-redefs-fn {handlers-var (assoc @handlers-var "carto_callers" spy)}
      (fn []
        (tools/handle-codebase-map
         {:command "carto_callers"
          :qn "alpha.ns/foo"
          :scope "hive-carto"
          :_caller_id "coordinator"
          :_caller_cwd "/home/charlie/PP/hive"
          :agent_id "coordinator"})))
    (is (map? @seen) "the spy handler ran")
    (testing "the caller's own params survive the strip"
      (is (= "hive-carto" (:scope @seen)))
      (is (= "alpha.ns/foo" (:qn @seen))))
    (testing "no transport key reaches the handler, in EITHER spelling"
      (is (= {} (select-keys @seen (vec common/transport-param-keys)))))
    (testing "a boundary-DERIVED key is handler input and is NOT stripped"
      (is (= :explicit (:scope-source @seen))))))

(deftest datalog-read-end-to-end
  (testing "datalog read dispatches through the read-only gate to a success envelope"
    (cis/seed-edges! [(cis/edge "e1" "a/foo" "b/bar" :depends-on "hive-carto")])
    (let [r (tools/handle-codebase-map {:command "datalog"
                                        :datalog "[:find ?e :where [?e :kg-edge/from _]]"
                                        :limit 3 :scope "hive-carto"})]
      (is (envelope? r))
      (is (not (err? r)))
      (is (str/includes? (text r) "\"success\":true")))))

(deftest datalog-rejects-mutating-spec-end-to-end
  (testing "a non-portable / mutating datalog spec is rejected at the boundary"
    (let [r (tools/handle-codebase-map {:command "datalog"
                                        :datalog "[:find ?e :where [(fulltext $ :kg-edge/to \"x\") [[?e]]]]"
                                        :limit 3 :scope "hive-carto"})]
      (is (envelope? r))
      ;; gate rejection surfaces as a non-success envelope (error or success:false)
      (is (not (str/includes? (text r) "\"success\":true"))))))
