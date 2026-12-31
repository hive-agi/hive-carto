;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.edge-index-verdict-test
  "A zero-row edge answer asserts completeness only when its scope resolved
   to an indexed project whose root contains the scope path."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.answer-rows :as ar]
            [hive-carto.cartography.handlers.edge-index :as ei]
            [hive-carto.cartography.handlers.scope-hint :as hint]
            [hive-carto.runtime.ports :as ports]))

(def ^:private root "/h/u/dotfiles/.local/bench/proj")
(def ^:private link "/h/u/.local/bench/proj")

(deftest verdict-undetermined-when-the-probe-could-not-run
  (is (nil? (ar/edge-index-verdict {:scope root :edges? nil :project-dir root}))))

(deftest verdict-blind-when-the-scope-holds-no-edges
  (is (= {:indexed? false} (ar/edge-index-verdict {:scope "proj" :edges? false}))))

(deftest verdict-blind-when-the-scope-path-lies-outside-the-index-root
  (testing "desired: the symlinked spelling of an indexed root is not 'indexed'"
    (is (= {:indexed? false :reason :scope-outside-index :index-root root}
           (ar/edge-index-verdict {:scope link :edges? true :project-dir root})))))

(deftest verdict-indexed-for-a-resolved-scope
  (testing "desired: the root, a subtree of it, and a project-id are all indexed"
    (is (= {:indexed? true} (ar/edge-index-verdict {:scope root :edges? true :project-dir root})))
    (is (= {:indexed? true} (ar/edge-index-verdict {:scope (str root "/src") :edges? true :project-dir root})))
    (is (= {:indexed? true} (ar/edge-index-verdict {:scope "proj" :edges? true :project-dir root}))))
  (testing "undesired: an unknown root demoting a scope with edges"
    (is (= {:indexed? true} (ar/edge-index-verdict {:scope link :edges? true :project-dir nil})))))

(deftest blind-summary-claims-no-coverage
  (let [v {:indexed? false :reason :scope-outside-index :index-root root}
        s (ar/answer-summary {:rows [] :dropped {}} "call sites" v)]
    (testing "desired: says it is blind and names the root"
      (is (str/starts-with? s "0 call sites; BLIND"))
      (is (str/includes? s root)))
    (testing "undesired: the completeness claim on a blind 0"
      (is (not (str/includes? s "analysed edges")))
      (is (not (str/includes? s "aliases resolved"))))
    (is (not (str/includes? (ar/answer-summary {:rows []} "callees" {:indexed? false})
                            "aliases resolved")))))

(deftest resolved-zero-keeps-its-summary
  (let [plain (ar/answer-summary {:rows []} "call sites")]
    (testing "undesired: weakening the summary of a genuinely resolved 0"
      (is (= plain (ar/answer-summary {:rows []} "call sites" {:indexed? true})))
      (is (= plain (ar/answer-summary {:rows []} "call sites" nil)))
      (is (str/includes? plain "analysed edges, aliases resolved")))
    (testing "undesired: a blind verdict overriding rows that were found"
      (is (str/starts-with? (ar/answer-summary {:rows [{:qn "a/f" :file "src/a.clj"}]}
                                               "call sites" {:indexed? false})
                            "1 call sites")))))

(deftest with-edge-index-threads-the-verdict
  (is (= {:x 1} (ei/with-edge-index {:x 1} nil)))
  (is (= {:edge-index {:indexed? true} :indexed? true :index-probe :edges}
         (ei/with-edge-index {} {:indexed? true})))
  (is (= {:edge-index   {:indexed? false :reason :scope-outside-index :index-root root}
          :indexed?     false
          :index-probe  :edges
          :index-reason :scope-outside-index
          :index-root   root}
         (ei/with-edge-index {} {:indexed? false :reason :scope-outside-index :index-root root}))))

(deftest scope-report-marks-an-outside-index-scope-blind
  (let [r (hint/scope-report {:hit-count 0 :scope link :scope-source :explicit
                              :indexed? false :index-probe :edges
                              :index-reason :scope-outside-index :index-root root})]
    (is (= {:indexed? false :reason :scope-outside-index :index-root root :probe :edges}
           (:index r)))
    (is (str/includes? (:hint r) "cannot SEE"))
    (is (str/includes? (:hint r) root)))
  (testing "undesired: the outside-index hint on an answer with hits"
    (is (nil? (hint/outside-index-hint {:hit-count 3 :index-reason :scope-outside-index})))))

(deftest edge-index-judges-the-spelling-that-filtered-the-rows
  (let [attrs (make-array java.nio.file.attribute.FileAttribute 0)
        real  (.toFile (java.nio.file.Files/createTempDirectory "carto-ei-real" attrs))
        proj  (doto (java.io.File. real "proj") .mkdirs)
        _     (spit (java.io.File. proj ".hive-project.edn") "{:project-id \"edge-index-probe\"}")
        link  (java.io.File. (.toFile (java.nio.file.Files/createTempDirectory "carto-ei-link" attrs)) "dot")
        _     (java.nio.file.Files/createSymbolicLink (.toPath link) (.toPath real) attrs)
        canon (.getCanonicalPath proj)
        via   (str (.getPath link) "/proj")]
    (ports/with-ports {:kg/slot-query (fn [_slot _q _inputs] [:depends-on])}
      (testing "desired: the canonical spelling of an indexed scope is indexed"
        (is (= {:indexed? true} (ei/edge-index canon []))))
      (testing "desired: an uncanonicalized symlink spelling is blind, naming the root"
        (is (= {:indexed? false :reason :scope-outside-index :index-root canon}
               (ei/edge-index via []))))
      (testing "undesired: a verdict on an answer that has rows"
        (is (nil? (ei/edge-index via [{:qn "a/f"}])))))
    (ports/with-ports {:kg/slot-query (fn [_slot _q _inputs] [])}
      (is (= {:indexed? false} (ei/edge-index canon [])) "no edges is blind"))
    (ports/with-ports {}
      (is (nil? (ei/edge-index canon [])) "no store is undetermined"))))
