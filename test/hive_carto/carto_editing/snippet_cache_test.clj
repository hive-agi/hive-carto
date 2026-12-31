;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.snippet-cache-test
  "snippet-cache lookup contract: a file's indexed forms are found by the `ns:`
   tag when its path derives a namespace, and by the `file:<abs>` tag when it
   does not — the case of a source file outside deps.edn :paths."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.carto-editing.bridges :as b]
            [hive-carto.carto-editing.snippet-cache :as sc]))

(defn- with-clean-cache [f]
  (sc/invalidate-snippet-cache!)
  (try (f) (finally (sc/invalidate-snippet-cache!))))

(use-fixtures :each with-clean-cache)

(defn- row
  "One carto snippet row as the indexer writes it: ns: + qn: + file: provenance."
  [id ns-name short file]
  {:id id :tags ["carto" (str "ns:" ns-name) "form:def" "vis:public"
                 (str "qn:" ns-name "/" short) (str "name:" short)
                 (str "file:" file) "line:5"]})

(deftest resolves-by-ns-tag-when-the-path-names-a-namespace
  (testing "a file under a derivable source root is queried by its ns: tag"
    (let [file "/proj/src/demo/core.clj"
          rows [(row "n1" "demo.core" "alpha" file)]]
      (is (= "demo.core" (b/file-path->ns-name file))
          "precondition: the path derives its ns")
      (with-redefs [b/query-memory (fn [tags _pid & _]
                                     (if (some #{"ns:demo.core"} tags) rows []))]
        (is (= ["n1"] (mapv :id (sc/find-carto-snippets-for-file file "demo"))))))))

(deftest recovers-extra-path-file-by-the-file-tag
  (testing "a file outside the derivable source roots (schemas/) derives no ns,
            yet its snippet-indexed forms are still found via the file: tag"
    (let [file "/proj/schemas/demo/engine/schema.clj"
          rows [(row "s1" "demo.engine.schema" "Foo" file)]]
      (is (nil? (b/file-path->ns-name file))
          "precondition: the pure path derivation genuinely misses this root")
      (with-redefs [b/query-memory (fn [tags _pid & _]
                                     (if (some #{(str "file:" file)} tags) rows []))]
        (is (= ["s1"] (mapv :id (sc/find-carto-snippets-for-file file "demo")))
            "file: tag fallback recovers the rows the ns: query cannot reach")))))

(deftest non-string-file-path-never-becomes-a-file-query
  (testing "nil path yields [] without issuing a degenerate `file:` query"
    (with-redefs [b/query-memory (fn [_tags _pid & _]
                                   (throw (ex-info "query must not be issued" {})))]
      (is (= [] (sc/find-carto-snippets-for-file nil "demo"))))))
