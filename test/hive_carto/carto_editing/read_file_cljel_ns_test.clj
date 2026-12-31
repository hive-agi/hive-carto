;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.read-file-cljel-ns-test
  "read-file's :ns label for a .cljel file.

   Measured 2026-12-07: read-file on hive-carto-flow-emacs/src/cljel/flow.cljel
   answered :ns \"cljel.flow\" while every form it listed is flow/<name>. The
   file declares (ns flow); the scan indexed it under that ns (cljel-file->ns
   reads the declared name first); \"cljel.flow\" is only the path derivation
   read-file tries first. The qns are right and the label is wrong."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.read-file :as rf]))

(defn- entry
  [ns-name short]
  {:id (str ns-name "/" short)
   :tags ["carto" (str "ns:" ns-name) (str "qn:" ns-name "/" short)]})

(deftest a-cljel-file-is-labelled-with-the-ns-its-forms-are-indexed-under
  (testing "the path derivation found nothing, the file: tag found the forms"
    (is (= "flow"
           (rf/label-ns "/p/src/cljel/flow.cljel" "cljel.flow" []
                        [(entry "flow" "move") (entry "flow" "next-frame")])))))

(deftest clojure-dialects-keep-the-path-derived-label
  (doseq [file ["/p/src/a/b.clj" "/p/src/a/b.cljc" "/p/src/a/b.cljs"]]
    (testing file
      (is (= "a.b" (rf/label-ns file "a.b" [] [(entry "other.ns" "f")]))))))

(deftest a-path-derived-ns-that-found-the-forms-is-kept
  (is (= "demo.core"
         (rf/label-ns "/p/src/demo/core.cljel" "demo.core"
                      [(entry "demo.core" "f")] [(entry "demo.core" "f")]))))

(deftest no-path-derived-ns-falls-back-to-the-stored-ns
  (doseq [file ["/p/schemas/x.clj" "/p/schemas/x.cljel"]]
    (is (= "x" (rf/label-ns file nil [] [(entry "x" "f")])))))
