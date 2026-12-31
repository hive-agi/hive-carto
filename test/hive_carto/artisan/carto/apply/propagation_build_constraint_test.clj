(ns hive-carto.artisan.carto.apply.propagation-build-constraint-test
  "A Go file whose header carries a build constraint (`//go:build integration`)
   is left out of the module's default build, so its immediate re-index finds
   zero rows. That is the expected answer for a create-file that landed, and
   it used to arrive as `ok? false` with 'indexed 0 forms'.

   an earlier bug report."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.propagation :as prop]
            [hive-carto.artisan.carto.apply.propagation.build-constraint :as bc]
            [hive-carto.cartography.lang.stub-tier :as stub]))

(def ^:private tagged
  "//go:build integration\n\npackage store\n\nfunc TestRoundTrip() {}\n")

(deftest the-header-constraint-is-found
  (is (= "//go:build integration" (bc/constraint tagged)))
  (is (= "// +build e2e" (bc/constraint "// Copyright\n// +build e2e\n\npackage x\n")))
  (testing "no constraint"
    (is (nil? (bc/constraint "package x\n\nfunc F() {}\n"))))
  (testing "a constraint-looking comment after the package clause is an ordinary comment"
    (is (nil? (bc/constraint "package x\n\n//go:build integration\nfunc F() {}\n"))))
  (testing "nil source"
    (is (nil? (bc/constraint nil)))))

(deftest only-go-files-are-classified
  (is (= :build-constrained (:reason (bc/constrained-answer "/p/a_test.go" tagged))))
  (is (nil? (bc/constrained-answer "/p/a.rs" tagged)))
  (is (nil? (bc/constrained-answer "/p/a.go" "package x\n"))))

(defn- project!
  "A scope whose only source root is src/."
  []
  (let [d (str (java.nio.file.Files/createTempDirectory
                "build-constraint" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (.mkdirs (io/file d "src" "store"))
    (spit (io/file d "deps.edn") "{:paths [\"src\"]}")
    d))

(defn- reindex [d file source]
  (#'prop/foreign-index-file-now!
   {:tier      (stub/toy-tier)
    :file-path file
    :scope     d
    :scan-fn   (fn [_] {:strategy :cold :indexed? true
                        :report {:provider :toy :files 1 :forms 4 :entries 4
                                 :edges-committed 0 :edges-dropped 0 :warnings []}})
    :count-fn  (fn [_ _] 0)
    :source-fn (fn [_] source)}))

(deftest a-build-constrained-go-file-inside-a-root-is-ok-and-says-so
  (let [d   (project!)
        out (reindex d (str d "/src/store/roundtrip_test.go") tagged)]
    (is (true? (:ok? out)) "the write landed; the default build leaves the file out")
    (is (= :build-constrained (:reason out)))
    (is (= "//go:build integration" (:constraint out)))
    (is (false? (:verified? out)))
    (is (nil? (:error out)))
    (is (str/includes? (str (:note out)) "build constraint"))))

(deftest an-unconstrained-zero-row-go-file-still-errors
  (let [d   (project!)
        out (reindex d (str d "/src/store/store.go") "package store\n")]
    (is (false? (:ok? out)))
    (is (str/includes? (str (:error out)) "NOT resolvable by qn"))
    (is (nil? (:reason out)))))

(deftest an-unreadable-file-keeps-the-error
  (let [d   (project!)
        out (#'prop/foreign-index-file-now!
             {:tier      (stub/toy-tier)
              :file-path (str d "/src/store/gone.go")
              :scope     d
              :scan-fn   (fn [_] {:strategy :cold :indexed? true :report {:forms 1}})
              :count-fn  (fn [_ _] 0)
              :source-fn (fn [_] (throw (java.io.FileNotFoundException. "gone")))})]
    (is (false? (:ok? out)))
    (is (some? (:error out)))))
