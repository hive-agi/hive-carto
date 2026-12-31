;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.config-subdir-scope-test
  "an earlier bug report: carto search scoped to a nested absolute
   SUBDIR of a project must narrow its hits to that subdir, not leak the whole
   parent project-id bucket.

   The carto index is bucketed per canonical project-id, so a query scoped to a
   directory below a project root answers from the entire project. These lock
   the post-filter that narrows single-scope hits to the under-path predicate.

   Filesystem-driven (a real tmp project with a `.hive-project.edn` root + two
   sibling subdirs); no store required — the filter is pure over `:file`."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.java.io :as io]
            [hive-carto.cartography.config :as config]))

;; =============================================================================
;; Tempdir fixture: a project root with a manifest + nested subdirs.
;; =============================================================================

(def ^:dynamic *root* nil)

(defn- rm-rf! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (rm-rf! c)))
  (.delete f))

(defn with-tmp-project [t]
  (let [d    (java.nio.file.Files/createTempDirectory
              "carto-subdir-test"
              (into-array java.nio.file.attribute.FileAttribute []))
        ;; Canonical so getCanonicalPath comparisons inside the SUT match.
        root (.getCanonicalFile (.toFile d))]
    (spit (io/file root ".hive-project.edn") (pr-str {:project-id "tmp-subdir-proj"}))
    (.mkdirs (io/file root "src" "a" "deep"))
    (.mkdirs (io/file root "src" "b"))
    (try
      (binding [*root* root] (t))
      (finally (rm-rf! root)))))

(use-fixtures :each with-tmp-project)

(defn- p [& segs] (.getPath (apply io/file *root* segs)))

;; =============================================================================
;; subdir-scope-path: detect a nested-subdir scope
;; =============================================================================

(deftest subdir-scope-path-detects-nested-subdir
  (testing "an absolute subdir below a project root resolves to that subdir path"
    (is (= (p "src" "a") (config/subdir-scope-path (p "src" "a")))))
  (testing "the project ROOT itself is not a subdir → nil (unchanged behavior)"
    (is (nil? (config/subdir-scope-path (.getPath *root*)))))
  (testing "a short-name project-id is never treated as a subdir"
    (is (nil? (config/subdir-scope-path "tmp-subdir-proj"))))
  (testing "an absolute path under NO manifest yields nil (no narrowing)"
    (is (nil? (config/subdir-scope-path "/tmp/carto-no-manifest-xyzzy-42")))))

;; =============================================================================
;; filter-hits-to-subdir: narrow hits to the under-path predicate
;; =============================================================================

(defn- hits []
  [{:qn "x/under-a"  :file (p "src" "a" "deep" "x.clj") :line 1}
   {:qn "x/under-b"  :file (p "src" "b" "y.clj")        :line 2}
   {:qn "x/at-root"  :file (p "top.clj")                :line 3}])

(deftest subdir-scope-returns-only-under-path-forms
  (testing "a subdir scope keeps ONLY hits whose :file lives under the subdir"
    (let [out (config/filter-hits-to-subdir (p "src" "a") (hits))]
      (is (= ["x/under-a"] (mapv :qn out))
          "hits under sibling src/b and the project root are dropped"))))

(deftest project-root-scope-is-unchanged
  (testing "a project-root scope narrows nothing — every hit survives"
    (is (= (hits) (config/filter-hits-to-subdir (.getPath *root*) (hits)))))
  (testing "a short-name scope narrows nothing"
    (is (= (hits) (config/filter-hits-to-subdir "tmp-subdir-proj" (hits))))))

(deftest subdir-filter-drops-hits-missing-a-file
  (testing "under an active subdir filter, a :file-less hit cannot be verified → dropped"
    (let [out (config/filter-hits-to-subdir
               (p "src" "a")
               (conj (hits) {:qn "x/no-file"}))]
      (is (= ["x/under-a"] (mapv :qn out))))))
