;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.core-test
  "Unit tests for the recipe registry (M1.3 of the carto power-up).

   The registry is a small mechanical wrapper around an atom; trifecta
   property facets aren't worth the noise. Just round-trip checks +
   rejection paths + builtin-registration sanity."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-carto.cartography.recipes.builtin]
            [clojure.set :as set]))

(defn- with-clean-registry
  "Wipe + re-register builtins around each test so isolation holds."
  [f]
  (registry/reset-registry!)
  (#'hive-carto.cartography.recipes.builtin/register-builtins!)
  (f))

(use-fixtures :each with-clean-registry)

;;; ============================================================================
;;; Builtins are loaded
;;; ============================================================================

(deftest builtins-are-registered
  (testing "the code-defined legacy recipes register at namespace-load time"
    (is (set/subset? #{"try-catch-to-hive-dsl" "try-finally-to-with-open"}
                     (registry/known-keys)))))

(deftest builtins-have-scan-fn
  (testing "every builtin entry exposes a callable :scan-fn"
    (doseq [k ["try-catch-to-hive-dsl" "try-finally-to-with-open"]]
      (let [entry (registry/get-recipe k)]
        (is (some? entry) (str "missing builtin: " k))
        (is (fn? (:scan-fn entry)) (str ":scan-fn must be callable for " k))))))

;;; ============================================================================
;;; register! / unregister! round-trips
;;; ============================================================================

(deftest register-and-lookup-round-trip
  (testing "registered recipe is retrievable by keyword AND by string :name"
    (let [entry {:name        "probe-recipe"
                 :description "test entry"
                 :scan-fn     (fn [_] [])}]
      (registry/register! :probe-recipe entry)
      (is (= "probe-recipe" (:name (registry/get-recipe :probe-recipe))))
      (is (= "probe-recipe" (:name (registry/get-recipe "probe-recipe")))))))

(deftest unregister-removes-entry
  (testing "unregister! drops the entry; subsequent lookup is nil"
    (registry/register! :temp {:name "temp" :scan-fn (fn [_] [])})
    (is (some? (registry/get-recipe :temp)))
    (registry/unregister! :temp)
    (is (nil? (registry/get-recipe :temp)))))

(deftest re-register-replaces-entry
  (testing "second register! under same key replaces the prior entry"
    (registry/register! :one {:name "one" :description "v1" :scan-fn (fn [_] [])})
    (registry/register! :one {:name "one" :description "v2" :scan-fn (fn [_] [:replaced])})
    (is (= "v2" (:description (registry/get-recipe :one))))))

;;; ============================================================================
;;; Validation
;;; ============================================================================

(deftest reject-entry-without-scan-fn-or-match
  (testing "register! refuses entries lacking both :scan-fn and :match"
    (is (thrown? Exception
                 (registry/register! :bad {:name "bad" :description "no impl"})))))

(deftest accept-data-defined-entry
  (testing "register! accepts entries with :match (interpreter follows in M1.3-followup)"
    (let [r (registry/register! :data-only
                                {:name        "data-only"
                                 :description "compiled by interpreter later"
                                 :match       {:call-to '#{some.ns/fn}}
                                 :rewrite     {:to '(other.ns/fn)}})]
      (is (= "data-only" (:name r)))
      (is (some? (registry/get-recipe :data-only))))))

;;; ============================================================================
;;; run-recipe
;;; ============================================================================

(deftest run-recipe-invokes-scan-fn
  (testing "run-recipe forwards params to the registered :scan-fn"
    (let [calls (atom [])]
      (registry/register! :recorder
                          {:name "recorder"
                           :scan-fn (fn [params] (swap! calls conj params) [])})
      (registry/run-recipe :recorder {:file "/x" :extra 1})
      (is (= [{:file "/x" :extra 1}] @calls)))))

(deftest run-recipe-unknown-throws
  (testing "run-recipe on an unknown key throws ::unknown-recipe"
    (try
      (registry/run-recipe :nope {})
      (is false "should have thrown")
      (catch clojure.lang.ExceptionInfo e
        (is (= ::registry/unknown-recipe (:type (ex-data e))))))))

(deftest run-recipe-data-only-dispatches-to-data-scan
  (testing "a :match-only entry routes to the data-scan interpreter"
    (registry/register! :data-only-2
                        {:name    "data-only-2"
                         :match   '(when (not ?p) ?body)
                         :rewrite '(when-not ?p ?body)})
    (testing "missing :file surfaces the interpreter's error map, not a throw"
      (is (= {:error "data-recipe scan-file: missing :file param"}
             (registry/run-recipe :data-only-2 {}))))
    (testing "with :file the interpreter returns hit-maps"
      (let [tmp (doto (java.io.File/createTempFile "carto-recipe-core-test" ".clj")
                  (.deleteOnExit))]
        (spit tmp "(ns probe.sample)\n(defn f [x] (when (not x) :nope))\n")
        (let [hits (registry/run-recipe :data-only-2 {:file (.getAbsolutePath tmp)})]
          (is (vector? hits))
          (is (= 1 (count hits)))
          (is (= "(when-not x :nope)"
                 (get-in (first hits) [:suggestion :new-body]))))))))
