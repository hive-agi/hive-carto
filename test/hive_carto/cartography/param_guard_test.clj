;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.param-guard-test
  "A search param the command does not read maps to the one meant, or the
   call is refused naming it. Never silently ignored (an earlier bug report: `project_id` searched scope hive-mcp)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.param-guard :as pg]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.test.check.generators :as gen]))

(def ^:private acc pg/search-accepted)

(deftest project-id-maps-to-scope
  (doseq [k [:project_id :project-id :projectId-unknown]]
    (when (not= k :projectId-unknown)
      (is (= {:ok {:scope "hive-knowledge" :name-pattern "x"}
              :mapped {k :scope}}
             (pg/check acc {k "hive-knowledge" :name-pattern "x"}))
          (str k " is folded onto :scope")))))

(deftest conflicting-scope-is-refused
  (let [r (pg/check acc {:scope "hive-mcp" :project_id "hive-knowledge"})]
    (is (:error r))
    (is (str/includes? (:error r) "scope"))))

(deftest same-scope-twice-is-fine
  (is (= {:scope "a"} (:ok (pg/check acc {:scope "a" :project-id "a"})))))

(deftest unknown-param-is-refused-with-suggestion
  (let [r (pg/check acc {:query "x" :namespace "hive-knowledge.crystal"})]
    (is (= ["namespace"] (:unknown r)))
    (is (str/includes? (:error r) "did you mean `ns-pattern`"))
    (is (str/includes? (:error r) "Nothing was searched"))))

(deftest snake-and-question-aliases-are-accepted
  (is (:ok (pg/check acc {:name_pattern "x" :code_only_ true :kg_rank_ "true"}))))

(deftest only-closed-commands-are-checked
  (is (= {:ok {:whatever 1}} (pg/guard-command "read-form" {:whatever 1})))
  (testing "carto_search is closed"
    (is (:error (pg/guard-command "carto_search" {:whatever 1})))))

(deftest insertion-parameters-are-closed
  (let [r (pg/guard-command "insert-form"
                            {:file "/tmp/example.clj" :after_qn "sample/alpha"
                             :new-body "(def beta 2)"})]
    (is (= ["after_qn"] (:unknown r)))
    (is (str/includes? (:error r) "did you mean `after`"))
    (is (str/includes? (:error r) "Nothing was inserted")))
  (is (:ok (pg/guard-command "insert-form"
                             {:file "/tmp/example.clj" :qn "sample/alpha"
                              :position "after" :preview? true
                              :new-body "(def beta 2)"}))))

(deftest insert-preview-and-reindex-params-pass-the-closed-boundary
  (doseq [k [:preview :preview? :dryRun :dry-run :dry-run? :reindex?]]
    (is (:ok (pg/guard-command "insert-form" {k true :file "a.clj" :new-body "(def x 1)"}))
        (str k " is read downstream and cannot be refused here")))
  (let [out (pg/guard-command "insert-form" {:content "(def x 1)"})]
    (is (= ["content"] (:unknown out)))
    (is (str/includes? (:error out) "did you mean `new-body`"))))

(deftest a-blank-param-is-no-request
  (testing "a model that fills every declared property sends \"\" for the ones it
            does not mean"
    (let [out (pg/guard-command "insert-form"
                                {:file "a.clj" :new-body "(def x 1)"
                                 :file_path "" :query "" :path "  " :template nil})]
      (is (= {:file "a.clj" :new-body "(def x 1)"} (:ok out)))))
  (testing "a filled unknown param is still refused"
    (is (= ["query"] (:unknown (pg/guard-command "insert-form"
                                                 {:file "a.clj" :query "x"})))))
  (testing "a blank scope alias does not fight an explicit scope"
    (is (= {:scope "a"} (:ok (pg/check acc {:scope "a" :project_id ""}))))))

(deftrifecta insert-guard-closed
  hive-carto.cartography.param-guard/guard-command
  {:golden-path "test/golden/cartography/insert-guard.edn"
   :apply? true
   :cases {:valid ["insert-form" {:file "a.clj" :after "scene/alpha"}]
           :preview ["insert-form" {:file "a.clj" :preview true :dryRun true :reindex? false}]
           :content-typo ["insert-form" {:content "(def x 1)"}]
           :typo ["insert-form" {:after_qn "scene/alpha"}]
           :other ["read-form" {:whatever 1}]}
   :xf #(if (:error %) (select-keys % [:unknown]) (:ok %))
   :gen (gen/let [k (gen/elements [:after :before :after_qn :before_qn :preview :dryRun :reindex? :content])
                  n (gen/elements ["alpha" "beta" "gamma"])]
          ["insert-form" {k (str "scene/" n)}])
   :pred #(or (map? (:ok %)) (vector? (:unknown %)))
   :num-tests 40
   :mutations [["open-everything" (fn [_ params] {:ok params})]
               ["reject-everything" (fn [& _] {:error "no" :unknown ["all"]})]
               ["reject-preview" (fn [cmd params]
                                   (pg/check (disj (get pg/closed-commands cmd) :preview)
                                             params "Nothing was inserted."))]]})

(deftest rewrite-accepted-list-does-not-advertise-refused-file-selectors
  (doseq [k [:file :file_path :path]]
    (let [out (pg/guard-command "rewrite" {:pattern "(inc ?x)" :to "?x" k "a.clj"})]
      (is (= [(name k)] (:unknown out)))
      (is (str/includes? (:error out) "paths"))
      (is (not (str/includes? (last (str/split (:error out) #"Accepted: ")) "file-path")))))
  (is (:ok (pg/guard-command "rewrite" {:paths ["a.clj"] :pattern "(inc ?x)" :to "?x"}))))
