;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-carto.carto-editing.rewrite-scope-test
  "Regression for CARTO-REWRITE-SCOPE-BLIND (4ed35bd7): apply-edit-script!
   path expansion walked the SERVER cwd (System/getProperty \"user.dir\")
   for :in-file globs, relative :paths, and the no-selector default —
   ignoring the caller's :scope. A rewrite meant for project X silently
   matched/edited files under wherever the MCP server runs. The fix threads
   a resolved scope-root through expand-paths/glob-paths so every relative
   selector is confined to the scope project dir."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [hive-carto.carto-editing.rewrite :as rw]))

(defn- mk-temp-project! []
  (let [root (doto (java.io.File/createTempFile "rw-scope" "")
               (.delete) (.mkdirs))
        sub  (doto (io/file root "src") (.mkdirs))
        a    (io/file sub "a.clj")
        b    (io/file sub "b.clj")]
    (spit a "(ns a) (def x 1)")
    (spit b "(ns b) (def y 2)")
    {:root (.getCanonicalPath root)
     :a    (.getCanonicalPath a)
     :b    (.getCanonicalPath b)}))

(deftest under-root-resolves-relative-never-cwd
  (let [ur #'rw/under-root]
    (testing "relative path joins under root"
      (is (= "/x/y/foo.clj" (ur "/x/y" "foo.clj"))))
    (testing "absolute path passes through verbatim"
      (is (= "/abs/foo.clj" (ur "/x/y" "/abs/foo.clj"))))
    (testing "blank / nil path degenerates to root itself"
      (is (= "/x/y" (ur "/x/y" "")))
      (is (= "/x/y" (ur "/x/y" nil))))))

(deftest expand-paths-confined-to-root-not-server-cwd
  (let [{:keys [root a b]} (mk-temp-project!)
        cwd (System/getProperty "user.dir")]
    (testing "no-selector default walks ROOT, not cwd"
      (let [files (rw/expand-paths root {:where {}})]
        (is (= 2 (count files)))
        (is (every? #(str/starts-with? % root) files))
        (is (not-any? #(str/starts-with? % cwd) files))))
    (testing ":in-file glob is confined to ROOT"
      (let [files (rw/expand-paths root {:where {:in-file "*.clj"}})]
        (is (= 2 (count files)))
        (is (every? #(str/starts-with? % root) files))
        (is (not-any? #(str/starts-with? % cwd) files))))
    (testing "relative :paths resolve UNDER root"
      (let [files (rw/expand-paths root {:where {:paths ["src/a.clj"]}})]
        (is (= 1 (count files)))
        (is (str/ends-with? (first files) "a.clj"))
        (is (str/starts-with? (first files) root))))
    (testing "absolute :paths pass through unchanged"
      (let [files (rw/expand-paths root {:where {:paths [b]}})]
        (is (= 1 (count files)))
        (is (str/ends-with? (first files) "b.clj"))))))

(deftest resolve-root-prefers-explicit-root
  (let [rr #'rw/resolve-root]
    (testing "explicit :root wins over :scope"
      (is (= "/explicit" (rr {:root "/explicit" :scope "hive-mcp"}))))
    (testing "blank :root falls through to a non-nil resolved dir"
      (is (string? (rr {:root "  " :scope nil})))
      (is (string? (rr {:scope nil}))))))
