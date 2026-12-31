;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.test-ops-scope-test
  "Scoped contracts for Carto's hot `run-tests` handler.

   `:directory` is transport-level project context, while `:dir` is the only
   bounded test-root selector. Keep these tests hermetic: no classloader
   mutation, dependency resolution, or real test namespaces."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.handlers.test-ops :as test-ops]))

(defn- body [response]
  (json/read-str (:text response) :key-fn keyword))

(defn- private-var [sym]
  (or (ns-resolve 'hive-carto.cartography.handlers.test-ops sym)
      (throw (ex-info "missing test-ops private seam" {:symbol sym}))))

(def ^:private no-deps {:added [] :present [] :failed {}})
(def ^:private no-paths {:injected [] :already [] :loader "test"})

(deftest explicit-scope-beats-directory-and-derived-namespace
  (testing "a caller-owned :scope must never be replaced by namespace prefix"
    (let [resolved (atom [])
          projects (atom [])]
      (with-redefs [config/resolve-scope-or-pwd (fn [scope]
                                                   (swap! resolved conj scope)
                                                   scope)
                    config/scope->project-dir   (fn [scope]
                                                   (swap! projects conj scope)
                                                   (str "/resolved" scope))
                    test-ops/inject-test-deps!   (constantly no-deps)
                    test-ops/inject-test-paths!  (constantly no-paths)]
        (let [result (body (test-ops/handle-run-tests
                            {:namespace "other-project.focused-test"
                             :scope "/caller/project"
                             :directory "/transport/project"
                             :preview? true}))]
          (is (= ["/caller/project"] @resolved))
          (is (= ["/caller/project"] @projects))
          (is (= "/caller/project" (:scope result)))
          (is (= "other-project.focused-test" (:would-run-namespace result)))
          (is (nil? (:would-run-dir result))
              ":directory must not turn a namespace run into a directory run")
          (is (nil? (:discovered result))))))))

(deftest directory-is-project-context-not-an-unbounded-test-root
  (testing "directory alone does not discover/run every test under a project"
    (let [discoveries (atom [])
          executed    (atom [])]
      (with-redefs-fn
        {#'config/resolve-scope-or-pwd identity
         #'config/scope->project-dir   identity
         #'test-ops/inject-test-deps!  (constantly no-deps)
         #'test-ops/inject-test-paths! (constantly no-paths)
         (private-var 'test-nses-in-dir) (fn [scan-dir _roots]
                                            (swap! discoveries conj scan-dir)
                                            ['unrelated.broken-test])
         (private-var 'run-one)          (fn [ns-sym]
                                            (swap! executed conj ns-sym)
                                            {:namespace (str ns-sym)
                                             :summary {:test 1 :pass 1 :fail 0 :error 0}
                                             :passed? true})}
        (fn []
          (let [result (body (test-ops/handle-run-tests
                              {:directory "/fixture/project"}))]
            (is (re-find #"provide :namespace" (:error result)))
            (is (empty? @discoveries))
            (is (empty? @executed))))))))

(deftest namespace-run-does-not-discover-unrelated-tests
  (testing "namespace mode loads exactly requested namespace, never sibling tests"
    (let [discoveries (atom [])
          executed    (atom [])]
      (with-redefs-fn
        {#'config/resolve-scope-or-pwd identity
         #'config/scope->project-dir   identity
         #'test-ops/inject-test-deps!  (constantly no-deps)
         #'test-ops/inject-test-paths! (constantly no-paths)
         (private-var 'test-nses-in-dir) (fn [scan-dir _roots]
                                            (swap! discoveries conj scan-dir)
                                            ['unrelated.broken-test])
         (private-var 'run-one)          (fn [ns-sym]
                                            (swap! executed conj ns-sym)
                                            {:namespace (str ns-sym)
                                             :summary {:test 1 :pass 1 :fail 0 :error 0}
                                             :passed? true})}
        (fn []
          (let [result (body (test-ops/handle-run-tests
                              {:namespace "fixture.focused-test"
                               :directory "/fixture/project"}))]
            (is (= "/fixture/project" (:scope result)))
            (is (= ['fixture.focused-test] @executed))
            (is (empty? @discoveries))))))))

(deftest dir-remains-the-bounded-test-root-selector
  (testing "only :dir selects files, relative to resolved project directory"
    (let [scanned  (atom [])
          executed (atom [])]
      (with-redefs-fn
        {#'config/resolve-scope-or-pwd identity
         #'config/scope->project-dir   (constantly "/fixture/project")
         #'test-ops/inject-test-deps!  (constantly no-deps)
         #'test-ops/inject-test-paths! (constantly no-paths)
         (private-var 'test-nses-in-dir) (fn [scan-dir _roots]
                                            (swap! scanned conj scan-dir)
                                            ['fixture.focused-test])
         (private-var 'run-one)          (fn [ns-sym]
                                            (swap! executed conj ns-sym)
                                            {:namespace (str ns-sym)
                                             :summary {:test 1 :pass 1 :fail 0 :error 0}
                                             :passed? true})}
        (fn []
          (let [result (body (test-ops/handle-run-tests
                              {:scope "/fixture/project"
                               :directory "/ignored/transport-context"
                               :dir "test/focused"}))]
            (is (= ["/fixture/project/test/focused"] @scanned))
            (is (= ['fixture.focused-test] @executed))
            (is (= 1 (:count result)))
            (is (true? (:passed? result)))))))))
