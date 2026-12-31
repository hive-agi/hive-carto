;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.carto-search-directory-test
  "FX1-B2: `carto_search :directory` must be honoured.

   The dispatcher (`tools/enrich-params-scope`) collapses an explicit
   `:directory` into its project ROOT as `:scope`, so a `:directory` nested
   below the root used to search the WHOLE project. `handle-carto-search` now
   narrows single-scope hits to the directory it was given.

   `cq/carto-search` is mocked; the project is a real tmp dir so
   `config/subdir-scope-path` resolves for real."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.data.json :as json]
            [clojure.java.io :as io]
            [hive-carto.cartography.handlers.kg-queries :as h]
            [hive-carto.carto-editing.queries :as cq]))

(def ^:dynamic *root* nil)

(defn- rm-rf! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (rm-rf! c)))
  (.delete f))

(defn with-tmp-project [t]
  (let [d    (java.nio.file.Files/createTempDirectory
              "carto-search-dir-test"
              (into-array java.nio.file.attribute.FileAttribute []))
        root (.getCanonicalFile (.toFile d))]
    (spit (io/file root ".hive-project.edn")
          (pr-str {:project-id "tmp-search-dir-proj"}))
    (.mkdirs (io/file root "src" "a"))
    (.mkdirs (io/file root "src" "b"))
    (try
      (binding [*root* root] (t))
      (finally (rm-rf! root)))))

(use-fixtures :each with-tmp-project)

(defn- p [& segs] (.getPath (apply io/file *root* segs)))

(defn- rows []
  [{:qn "x/in-a"   :file (p "src" "a" "x.clj") :line 1 :type "defn" :visibility "public"}
   {:qn "x/in-b"   :file (p "src" "b" "y.clj") :line 2 :type "defn" :visibility "public"}
   {:qn "x/at-top" :file (p "top.clj")         :line 3 :type "defn" :visibility "public"}])

(defn- body [resp] (json/read-str (:text resp) :key-fn keyword))

(defn- qns [b] (mapv :qn (:results b)))

(deftest nested-directory-narrows-hits
  (testing ":directory below the project root keeps only hits under it, even though
            the dispatcher has already collapsed :scope to the project root"
    (with-redefs [cq/carto-search (fn [_] (rows))]
      (let [b (body (h/handle-carto-search
                     {:directory (p "src" "a")
                      :scope     (.getPath *root*)}))]
        (is (= ["x/in-a"] (qns b)))
        (is (= 1 (:count b)))
        (is (= (p "src" "a") (:narrowed-to b)))))))

(deftest project-root-directory-narrows-nothing
  (testing ":directory equal to the project root is not a subdir"
    (with-redefs [cq/carto-search (fn [_] (rows))]
      (let [b (body (h/handle-carto-search
                     {:directory (.getPath *root*)
                      :scope     (.getPath *root*)}))]
        (is (= 3 (:count b)))
        (is (not (contains? b :narrowed-to)))))))

(deftest directory-wins-over-root-scope
  (testing "a nested :directory wins over a :scope that is only the project root"
    (with-redefs [cq/carto-search (fn [_] (rows))]
      (let [b (body (h/handle-carto-search
                     {:directory (p "src" "b")
                      :scope     (.getPath *root*)}))]
        (is (= ["x/in-b"] (qns b)))))))

(deftest nested-scope-still-narrows-without-directory
  (testing "legacy behaviour: a nested-path :scope alone still narrows"
    (with-redefs [cq/carto-search (fn [_] (rows))]
      (let [b (body (h/handle-carto-search {:scope (p "src" "a")}))]
        (is (= ["x/in-a"] (qns b)))))))

(deftest narrowed-search-overfetches-then-applies-limit
  (testing "the subdir filter runs after the store limit, so the store is asked for
            more than :limit and the limit is applied to the narrowed rows"
    (let [seen (atom nil)
          many (vec (concat
                     (for [i (range 30)]
                       {:qn (str "x/b" i) :file (p "src" "b" (str i ".clj")) :line 1})
                     (for [i (range 5)]
                       {:qn (str "x/a" i) :file (p "src" "a" (str i ".clj")) :line 1})))]
      (with-redefs [cq/carto-search (fn [params] (reset! seen params) many)]
        (let [b (body (h/handle-carto-search
                       {:directory (p "src" "a")
                        :scope     (.getPath *root*)
                        :limit     3}))]
          (is (> (:limit @seen) 3) "store window widened beyond :limit")
          (is (= 3 (:count b)) "limit applied after narrowing")
          (is (every? #(.startsWith ^String % "x/a") (qns b))))))))

(deftest un-narrowed-search-keeps-requested-limit
  (testing "no subdir => the store gets exactly the caller's :limit"
    (let [seen (atom nil)]
      (with-redefs [cq/carto-search (fn [params] (reset! seen params) (rows))]
        (h/handle-carto-search {:scope (.getPath *root*) :limit 7})
        (is (= 7 (:limit @seen)))))))

(deftest directory-ignored-on-multi-scope-path
  (testing ":scopes (plural) is never narrowed by :directory"
    (with-redefs [cq/carto-search (fn [_] (rows))]
      (let [b (body (h/handle-carto-search
                     {:scopes    [(.getPath *root*)]
                      :directory (p "src" "a")}))]
        (is (= 3 (:count b)))
        (is (not (contains? b :narrowed-to)))))))
