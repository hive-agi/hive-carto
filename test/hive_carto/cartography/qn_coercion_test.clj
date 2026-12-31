;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.qn-coercion-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.cartography.test-support.carto-isolation]
            [hive-dsl.result :as r]
            [hive-test.isolation :as iso]))

(use-fixtures :each (iso/with-isolations :carto))

(def ^:private coerce-command-qns
  (deref (requiring-resolve
          'hive-carto.cartography.tools/coerce-command-qns)))

(defn- body
  [response]
  (json/read-str (:text response) :key-fn keyword))

(defn- carto-definition
  [command qn]
  (body (tools/handle-codebase-map
         {:command command :qn qn :scope "hive-carto"})))

(deftest public-boundary-decodes-qns-after-command-resolution
  (testing "separator variants resolve first, then share one qn coercion path"
    (doseq [command ["carto_definition" "carto-definition" "carto definition"]]
      (let [result (carto-definition command
                                     "  alpha.ns/matches-&gt;patches  ")]
        (is (nil? (:error result)))
        (is (= "alpha.ns/matches->patches" (:qn result))))))
  (testing "legacy :function alias is coerced at the same boundary"
    (let [result (body (tools/handle-codebase-map
                        {:command "carto_callers"
                         :function " alpha.ns/matches&#45;&#62;patches "
                         :scope "hive-carto"}))]
      (is (nil? (:error result)))
      (is (= "alpha.ns/matches->patches" (:qn result))))))

(deftest public-boundary-does-not-double-decode
  (let [result (carto-definition "carto_definition"
                                 "alpha.ns/matches-&amp;gt;patches")]
    (is (nil? (:error result)))
    (is (= "alpha.ns/matches-&gt;patches" (:qn result)))))

(deftest encoded-arrow-qn-reaches-write-form-preview
  (let [file (java.io.File/createTempFile "carto-qn-coercion-" ".clj")]
    (try
      (spit file (str "(ns alpha.ns)\n"
                      "(defn matches->patches [] :old)\n"))
      (let [result (body (tools/handle-codebase-map
                          {:command "write-form"
                           :qn " alpha.ns/matches-&gt;patches "
                           :new-body "(defn matches->patches [] :new)"
                           :file (.getAbsolutePath file)
                           :scope "hive-carto"
                           :preview? true}))]
        (is (nil? (:error result)))
        (is (true? (:ok result)))
        (is (= "alpha.ns/matches->patches" (:qn result)))
        (is (re-find #":new" (:new-content result))))
      (finally
        (.delete file)))))

(deftest public-boundary-rejects-malformed-qns-before-lookup
  (doseq [qn [42 "unqualified" "alpha.ns/too/many"]]
    (let [result (carto-definition "carto_definition" qn)]
      (is (re-find #"^Invalid qn:" (:error result)))
      (is (or (re-find #"expected a string" (:error result))
              (re-find #"exactly one '/'" (:error result)))))))

(deftest anchor-and-dispatch-compatibility-survives-central-coercion
  (testing "dispatch suffix is preserved, including its namespaced-keyword slash"
    (let [result (coerce-command-qns
                  "delete-form"
                  {:qn " alpha.ns/calc::cmd&#47;create "})]
      (is (r/ok? result))
      (is (= "alpha.ns/calc::cmd/create" (get-in result [:ok :qn])))))
  (testing "write/insert short-anchor behavior remains supported"
    (let [write-result (coerce-command-qns
                        "write-form" {:qn " matches-&gt;patches "})
          insert-result (coerce-command-qns
                         "insert-form"
                         {:after " before-&gt;form "
                          :before "alpha.ns/after&#45;&#62;form"})]
      (is (= "matches->patches" (get-in write-result [:ok :qn])))
      (is (= "before->form" (get-in insert-result [:ok :after])))
      (is (= "alpha.ns/after->form" (get-in insert-result [:ok :before])))))
  (testing "carto_refs keeps its documented unqualified-symbol mode"
    (let [result (coerce-command-qns
                  "carto_refs" {:symbol " matches-&gt;patches "})]
      (is (= "matches->patches" (get-in result [:ok :symbol]))))))

(deftest insert-boundary-decodes-every-anchor-before-refusing-conflicts
  ;; Review round 3, item 7: a wire-encoded second key is not ignored, and
  ;; the first decoded key is the very key the handler chooses on agreement.
  (let [file (java.io.File/createTempFile "carto-anchor-conflict-" ".clj")
        source "(ns alpha.ns)\n(defn left [] 1)\n(defn right [] 2)\n"
        invoke (fn [params]
                 (body (tools/handle-codebase-map
                        (merge {:command "insert-form" :file (.getAbsolutePath file)
                                :new-body "(def inserted 0)" :preview? true
                                :scope "hive-carto"}
                               params))))]
    (try
      (spit file source)
      (let [conflict (invoke {:after " alpha.ns/left " :qn " alpha.ns/r&#105;ght "})
            agree (invoke {:after " alpha.ns/left " :qn "alpha.ns/left"})]
        (is (= :carto/conflicting-anchors (keyword (:type conflict))) (pr-str conflict))
        (is (= {:after "alpha.ns/left" :qn "alpha.ns/right"} (:anchors conflict)))
        (is (= 3 (:insert-line agree)) (pr-str agree))
        (is (= source (slurp file)) "neither a refusal nor a preview writes"))
      (finally (.delete file)))))
