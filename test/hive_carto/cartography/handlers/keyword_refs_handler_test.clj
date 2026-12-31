;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.keyword-refs-handler-test
  "End-to-end coverage for `carto refs` with a KEYWORD target, run live through
   clj-kondo over two throwaway projects under one aggregate root.

   Covers what an agent asks: where is `:ns/name` used, in one project and
   across several; keywords in strings and comments do not count; `::kw` and
   `::alias/kw` resolve; every hit carries file, line, source line and the
   enclosing form. Also covers the aggregate-root scope, which must fail with
   the child project ids rather than as an unexplained miss."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.handlers.common :as common]
            [hive-carto.cartography.handlers.refs :as handler]
            [hive-carto.cartography.search-paths :as sp]))

(def ^:dynamic *root* nil)

(defn- write! [root rel content]
  (let [f (io/file root rel)]
    (io/make-parents f)
    (spit f content)))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(def ^:private registry-src
  (str "(ns reg.core\n"
       "  (:require [reg.ext :as ext]))\n"
       "\n"
       "(def extension-key\n"
       "  \"Registers under :block/frontier, which is prose, not a keyword.\"\n"
       "  :block/frontier)\n"
       "\n"
       ";; :block/frontier in a comment must not count\n"
       "(ext/register! :block/frontier (fn [] ::local))\n"))

(def ^:private consumer-src
  (str "(ns use.core\n"
       "  (:require [reg.core :as rc]))\n"
       "\n"
       "(defn lookup [m]\n"
       "  [(get m :block/frontier) (get m ::rc/extension) (get m ::nope/extension)])\n"))

(defn- tmp-root-fixture [f]
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "carto-kw-refs" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (write! root "proj-a/.hive-project.edn" "{:project-id \"kw-proj-a\"}")
      (write! root "proj-a/src/reg/core.clj" registry-src)
      (write! root "proj-b/.hive-project.edn" "{:project-id \"kw-proj-b\"}")
      (write! root "proj-b/src/use/core.clj" consumer-src)
      (binding [*root* root] (f))
      (finally (delete-tree! root)))))

(use-fixtures :once tmp-root-fixture)

(defn- dir [child] (str (io/file *root* child)))

(defn- refs [params]
  (with-redefs [common/text-result identity]
    (handler/handle-carto-refs params)))

(deftest keyword-refs-in-one-project
  (let [r (refs {:qn ":block/frontier" :scope (dir "proj-a")})]
    (testing "the command reports a keyword target, not a symbol one"
      (is (= "carto_refs" (:command r)))
      (is (= :keyword (:target-kind r)))
      (is (= {:ns "block" :name "frontier" :auto-resolved? false} (:resolved r))))
    (testing "the def value and the register! argument count; docstring and comment do not"
      (is (= 2 (:count r)))
      (is (= [6 9] (map :line (:references r)))))
    (testing "each hit carries file, line, source line and enclosing form"
      (let [[in-def top] (:references r)]
        (is (str/ends-with? (:file in-def) "reg/core.clj"))
        (is (= "reg.core/extension-key" (:qn in-def)))
        (is (= ":block/frontier)" (:context in-def)))
        (is (= "reg.core" (:qn top)))
        (is (true? (:top-level? top)))
        (is (= "ext/register!" (:form-head top)))
        (is (= 9 (:form-line top)))
        (is (str/starts-with? (:context top) "(ext/register! :block/frontier"))))))

(deftest keyword-refs-across-projects
  (let [r (refs {:qn ":block/frontier" :scopes [(dir "proj-a") (dir "proj-b")]})]
    (is (= 3 (:count r)))
    (is (= 2 (count (distinct (map :file (:references r))))))
    (is (some #(= "use.core/lookup" (:qn %)) (:references r)))))

(deftest auto-resolved-keywords
  (testing "::local resolves to the ns it is written in"
    (let [r (refs {:qn ":reg.core/local" :scope (dir "proj-a")})]
      (is (= 1 (:count r)))
      (is (true? (:auto-resolved? (first (:references r)))))))
  (testing "::rc/extension resolves through the alias; ::nope/extension is reported apart"
    (let [r (refs {:qn ":reg.core/extension" :scope (dir "proj-b")})]
      (is (= 1 (:count r)))
      (is (= "rc" (:alias (first (:references r)))))
      (is (= 1 (count (:unresolved-auto-resolved r))))
      (is (string? (:hint r))))))

(deftest auto-resolved-target-is-refused-with-a-fix
  (let [r (refs {:qn "::frontier" :scope (dir "proj-a")})]
    (is (str/includes? (:text r) "\"error\""))
    (is (str/includes? (str/replace (:text r) "\\/" "/") ":your.ns/frontier"))))

(deftest aggregate-root-scope-names-its-children
  (testing "search-paths refuses with the child project ids and the :scopes fix"
    (let [{:keys [error]} (sp/resolve-search-paths {:scope (str *root*)})]
      (is (string? error))
      (is (str/includes? error "kw-proj-a"))
      (is (str/includes? error "kw-proj-b"))
      (is (str/includes? error ":scopes"))))
  (testing "carto refs surfaces the same actionable error"
    (let [r (refs {:qn ":block/frontier" :scope (str *root*)})]
      (is (str/includes? (pr-str r) "kw-proj-a")))))
