;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.form-ops-delete-file-foreign-test
  "Deleting a file a foreign tier claims.

   Reaping the file's own rows is the whole job for Clojure, where a namespace
   is a file. It is not for a language whose unit is larger: a Go package spans
   files, so removing one can change what the REMAINING declarations of that
   package bind to and which interfaces they satisfy. Those rows belong to
   files nobody reaped, so only a re-index can correct them.

   Sibling of propagation-foreign-test, which holds the same line for
   create-file."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.delete-file :as delete-file]
            [hive-carto.cartography.handlers.foreign-ops :as foreign-ops]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.lang.stub-tier :as stub]
            [hive-carto.cartography.lang.tier :as lang-tier]
            [clojure.data.json :as json]))

(def ^:private foreign-file "/tmp/acme/internal/store/store.toy")
(def ^:private clj-file "/tmp/acme/src/acme/core.clj")

(defn- payload
  "The handler answers `{:type \"text\" :text <json>}`; read the map back out.

   Keyword VALUES cross the wire as strings (`common/faithful-json-value`),
   so assert `\"git-rm\"`, not `:git-rm`. Keys are keywordized."
  [result]
  (json/read-str (:text result) :key-fn keyword))

(defn- deleted
  [dry-run?]
  {:file foreign-file :scope "acme" :method :git-rm
   :entries {:count 4} :dry-run? dry-run?})

(defmacro ^:private with-tier
  "`claims` decides which paths the toy tier claims."
  [claims & body]
  `(with-redefs [lang-tier/any-tier?     (constantly true)
                 lang-tier/tier-for-path (fn [p#] (when (~claims p#) (stub/toy-tier)))
                 config/resolve-scan-scope
                 (constantly {:project-id "acme" :project-dir "/tmp/acme"})]
     ~@body))

(deftest an-applied-foreign-delete-reindexes-the-scope
  (let [scanned (atom ::never)]
    (with-tier #(str/ends-with? % ".toy")
      (with-redefs [delete-file/delete-file! (fn [_] (deleted false))
                    foreign-ops/polyglot-reindex!
                    (fn [scope]
                      (reset! scanned scope)
                      {:strategy :cold :indexed? true
                       :report {:provider :toy :files 8 :forms 37
                                :entries 37 :edges-committed 90}})]
        (let [r (payload (form-ops/handle-delete-file
                          {:file foreign-file :scope "acme" :i-mean-it true}))]
          (testing "the scope was re-indexed, through the shared lever"
            (is (= "acme" @scanned)))
          (testing "and the caller is told, with the scan's own numbers"
            (is (true? (:foreign? r)))
            (is (true? (get-in r [:reindex :reindexed?])))
            (is (= 37 (get-in r [:reindex :forms])))))))))

(deftest a-dry-run-reindexes-nothing
  (testing "a preview must not have effects — that is what makes it a preview"
    (let [scanned (atom false)]
      (with-tier #(str/ends-with? % ".toy")
        (with-redefs [delete-file/delete-file! (fn [_] (deleted true))
                      foreign-ops/polyglot-reindex!
                      (fn [_] (reset! scanned true) {:indexed? true})]
          (let [r (payload (form-ops/handle-delete-file
                            {:file foreign-file :scope "acme"}))]
            (is (false? @scanned))
            (is (nil? (:reindex r)))
            (is (true? (:dry-run? r)))))))))

(deftest a-clojure-file-is-not-routed-through-the-foreign-reindex
  (let [scanned (atom false)]
    (with-tier #(str/ends-with? % ".toy")
      (with-redefs [delete-file/delete-file! (fn [_] (assoc (deleted false) :file clj-file))
                    foreign-ops/polyglot-reindex!
                    (fn [_] (reset! scanned true) {:indexed? true})]
        (let [r (payload (form-ops/handle-delete-file
                          {:file clj-file :scope "acme" :i-mean-it true}))]
          (is (false? @scanned)
              "no tier claims .clj, so the foreign re-index never runs")
          (is (nil? (:foreign? r)))
          (is (nil? (:reindex r))))))))

(deftest a-reindex-that-throws-does-not-lose-the-delete
  (testing "the file is already gone; the re-index is the weaker half"
    (with-tier #(str/ends-with? % ".toy")
      (with-redefs [delete-file/delete-file! (fn [_] (deleted false))
                    foreign-ops/polyglot-reindex!
                    (fn [_] (throw (ex-info "scan blew up" {})))]
        (let [r (payload (form-ops/handle-delete-file
                          {:file foreign-file :scope "acme" :i-mean-it true}))]
          (is (= "git-rm" (:method r)) "the delete is still reported")
          (is (false? (get-in r [:reindex :reindexed?]))
              "and the failed re-index is reported as a failure, not omitted"))))))

(deftest a-degraded-leg-is-reported-as-not-reindexed
  (with-tier #(str/ends-with? % ".toy")
    (with-redefs [delete-file/delete-file! (fn [_] (deleted false))
                  foreign-ops/polyglot-reindex!
                  (fn [_] {:strategy :none :reason :unresolvable-scope})]
      (let [r (payload (form-ops/handle-delete-file
                        {:file foreign-file :scope "acme" :i-mean-it true}))]
        (is (false? (get-in r [:reindex :reindexed?])))
        (is (= "unresolvable-scope" (get-in r [:reindex :reason])))))))
