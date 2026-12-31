;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.handlers.agent-facing-read-test
  "What an agent needs from a read command: the parameter name the tool schema
   advertises is accepted, and a callers answer states the namespaces outright."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.kg-queries :as kq]
            [hive-carto.cartography.handlers.refs :as refs]))

(deftest refs-target-accepts-every-name-the-qn-commands-accept
  (testing ":qn wins, then :symbol, then :function"
    (is (= "a.b/c" (refs/target-of {:qn "a.b/c" :symbol "x/y" :function "p/q"})))
    (is (= "x/y" (refs/target-of {:symbol "x/y" :function "p/q"})))
    (is (= "p/q" (refs/target-of {:function "p/q"}))))
  (testing "no target is the blank string the handler's own guard rejects"
    (is (= "" (refs/target-of {})))
    (is (re-find #"provide :qn"
                 (:error (json/read-str (:text (refs/handle-carto-refs {}))
                                        :key-fn keyword))))))

(deftest caller-namespaces-is-the-sorted-distinct-namespace-set
  (testing "several callers in one namespace collapse to it"
    (is (= ["a.b" "c.d"]
           (kq/caller-namespaces [{:qn "c.d/f"} {:qn "a.b/g"} {:qn "a.b/h"} {:qn "c.d/f"}]))))
  (testing "a dispatch suffix or a slash in the name stays on the name side"
    (is (= ["a.b"] (kq/caller-namespaces [{:qn "a.b/render::html"} {:qn "a.b//"}]))))
  (testing "a row with no qn, or a qn with no namespace, is skipped"
    (is (= ["a.b"] (kq/caller-namespaces [{:file "x.clj"} {:qn "bare"} {:qn "a.b/f"}]))))
  (testing "no rows is no namespaces"
    (is (= [] (kq/caller-namespaces [])))
    (is (= [] (kq/caller-namespaces nil)))))

(deftest compact-rows-state-the-root-once-and-keep-what-distinguishes-an-edge
  (let [stored [{:qn "b.c/g" :id "u2" :file "/repo/src/b/c.clj" :definition-file "/repo/src/b/c.clj"
                 :line 9 :col 3 :definition-line 4 :confidence 0.95 :source-type "automated"}
                {:qn "a.b/f" :id "u1" :file "/repo/test/a/b_test.clj" :line 20 :confidence 0.85
                 :source-type "macroexpanded"}]
        {:keys [root rows]} (kq/compact-rows stored)]
    (testing "the shared directory is stated once and files are relative to it"
      (is (= "/repo/" root))
      (is (= ["test/a/b_test.clj" "src/b/c.clj"] (mapv :file rows))))
    (testing "rows are sorted by qn and a plain call keeps only qn, file and line"
      (is (= ["a.b/f" "b.c/g"] (mapv :qn rows)))
      (is (= {:qn "b.c/g" :file "src/b/c.clj" :line 9} (second rows))))
    (testing "an edge that is not a plain analysed call still says so"
      (is (= "macroexpanded" (:source-type (first rows))))
      (is (= 0.85 (:confidence (first rows)))))
    (testing "the compact form is smaller than the stored one"
      (is (< (count (pr-str (kq/compact-rows stored))) (count (pr-str stored))))))
  (testing "rows with nothing in common carry no root and keep their paths"
    (is (= {:rows [{:qn "a/f" :file "/x/a.clj"} {:qn "b/g" :file "/y/b.clj"}]}
           (kq/compact-rows [{:qn "a/f" :file "/x/a.clj"} {:qn "b/g" :file "/y/b.clj"}]))))
  (testing "a row without a file is kept"
    (is (= {:rows [{:qn "a/f"}]} (kq/compact-rows [{:qn "a/f" :id "u"}]))))
  (testing "no rows is no rows"
    (is (= {:rows []} (kq/compact-rows [])))
    (is (nil? (kq/common-root [])))))

(deftest compact-caller-and-callee-answers-identify-unresolved-targets
  (let [missing [{:qn "orphan" :id "target-42" :file nil :line nil
                  :missing-entry? true :confidence 0.9}]
        expected {:qn "orphan" :id "target-42" :missing-entry? true}]
    (is (= {:callers [expected]} (kq/shaped-rows :callers missing {})))
    (is (= {:callees [expected]} (kq/shaped-rows :callees missing {})))
    (is (= {:callers missing} (kq/shaped-rows :callers missing {:verbose true})))))

(deftest verbose-returns-the-stored-rows-unchanged
  (let [stored [{:qn "a.b/f" :id "u1" :file "/repo/src/a/b.clj" :line 2 :confidence 0.95}]]
    (is (= {:callers stored} (kq/shaped-rows :callers stored {:verbose true})))
    (is (= {:callers stored} (kq/shaped-rows :callers stored {:verbose "true"})))
    (is (= {:callers [{:qn "a.b/f" :file "b.clj" :line 2}] :root "/repo/src/a/"}
           (kq/shaped-rows :callers stored {})))
    (is (= {:callees []} (kq/shaped-rows :callees [] {})))))

(deftest a-scope-directory-anchors-the-root-so-src-and-test-stay-apart
  (let [stored [{:qn "a.q/f" :file "/repo/src/a/q.clj" :line 3}
                {:qn "a.w/g" :file "/repo/src/a/w.clj" :line 7}]]
    (testing "without a scope the shared directory swallows src/"
      (is (= ["q.clj" "w.clj"] (mapv :file (:rows (kq/compact-rows stored))))))
    (testing "the scope directory is the root, with or without a trailing slash"
      (doseq [scope ["/repo" "/repo/"]]
        (is (= {:callers [{:qn "a.q/f" :file "src/a/q.clj" :line 3}
                          {:qn "a.w/g" :file "src/a/w.clj" :line 7}]
                :root "/repo/"}
               (kq/shaped-rows :callers stored {:scope scope})))))
    (testing "a scope that is not a directory path, or that a file lies outside, falls back"
      (is (= "/repo/src/a/" (:root (kq/compact-rows stored "hive-carto"))))
      (is (= "/repo/src/a/" (:root (kq/compact-rows stored "/elsewhere")))))
    (testing "a directory prefix is not a path prefix"
      (is (= "/repo/src/a/" (:root (kq/compact-rows stored "/rep")))))))
