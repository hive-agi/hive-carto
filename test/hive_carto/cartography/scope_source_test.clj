;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scope-source-test
  "Resolution order of a scopeless carto call (CARTO-SEARCH-CALLER-SCOPE).

   Lab traces, 2026-11-26: `carto search query=<name>` with no scope answered
   ~240 chars of nothing, because the scope came from the MCP SERVER's cwd.
   The boundary already injects the caller's cwd as :_caller_cwd; this locks
   that it is consulted, and in which order.

   Every case runs on data ports: no disk, no cwd, no checkout location."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scope-source :as ss]
            [hive-carto.cartography.tools :as tools]))

(def ^:private ports
  "Each port answers a scope that names the port, so a case can see which
   one resolution consulted."
  {:directory-root (fn [d] (str "dir:" d))
   :file-scope     (fn [p] (str "file:" (:file p)))
   :caller-root    (fn [cwd] (when-not (= cwd "/no/project") (str "caller:" cwd)))
   :server-scope   (constantly "server")})

(def ^:private cases
  ;; [label params expected-scope expected-source]
  [["explicit :scope wins over everything"
    {:scope "named" :directory "/d" :-caller-cwd "/c"} nil :explicit]
   ["explicit :scopes wins over the caller cwd"
    {:scopes ["a" "b"] :-caller-cwd "/c"} nil :explicit]
   [":directory wins over the caller cwd"
    {:directory "/d" :-caller-cwd "/c"} "dir:/d" :explicit]
   [":file wins over the caller cwd"
    {:file "/f/x.clj" :-caller-cwd "/c"} "file:/f/x.clj" :explicit]
   ["the injected caller cwd (normalized spelling) beats the server cwd"
    {:-caller-cwd "/c"} "caller:/c" :caller-cwd]
   ["the injected caller cwd (raw spelling)"
    {:_caller_cwd "/c"} "caller:/c" :caller-cwd]
   ["a caller-supplied working_directory"
    {:working_directory "/w"} "caller:/w" :caller-cwd]
   ["the boundary injection outranks working_directory"
    {:-caller-cwd "/c" :working-directory "/w"} "caller:/c" :caller-cwd]
   ["a blank caller cwd is no caller cwd"
    {:-caller-cwd "  "} "server" :server-cwd]
   ["a caller cwd under no project falls back to the server cwd"
    {:-caller-cwd "/no/project"} "server" :server-cwd]
   ["no signal at all: the server cwd"
    {} "server" :server-cwd]
   [":paths alone takes its project from the caller, reported explicit"
    {:paths ["src"] :-caller-cwd "/c"} "caller:/c" :explicit]])

(deftest resolution-order-is-explicit-then-caller-then-server
  (doseq [[label params scope source] cases]
    (testing label
      (let [r (ss/resolve-scope params ports)]
        (is (= source (:scope-source r)))
        (is (= scope (:scope r)))))))

(deftest only-a-server-cwd-scope-is-a-guess
  (is (ss/inferred? :server-cwd))
  (is (ss/inferred? :derived-from-cwd) "legacy spelling still reads as a guess")
  (is (not (ss/inferred? :caller-cwd)))
  (is (not (ss/inferred? :explicit))))

(deftest the-tool-boundary-applies-the-order
  (binding [tools/*scope-ports* ports]
    (let [enrich #'tools/enrich-params-scope]
      (testing "a scopeless search with a caller cwd searches the caller's project"
        (is (= {:scope "caller:/c" :scope-source :caller-cwd}
               (select-keys (enrich {:query "x" :-caller-cwd "/c"})
                            [:scope :scope-source]))))
      (testing "without one, the server's project, stamped as such"
        (is (= {:scope "server" :scope-source :server-cwd}
               (select-keys (enrich {:query "x"}) [:scope :scope-source]))))
      (testing "an explicit scope is kept as given"
        (is (= {:scope "named" :scope-source :explicit}
               (select-keys (enrich {:scope "named" :-caller-cwd "/c"})
                            [:scope :scope-source])))))))

(deftest a-batched-op-inherits-the-callers-cwd
  (testing "multi keeps the caller cwd past transport stripping"
    (is (= "/c" (:-caller-cwd (#'tools/handler-params "multi" {:_caller_cwd "/c" :ops []})))))
  (testing "a lone command never sees the transport key"
    (binding [tools/*scope-ports* ports]
      (is (not (contains? (#'tools/handler-params "carto_search" {:_caller_cwd "/c"})
                          :_caller_cwd))))))

(defn- tmp-dir!
  ^java.io.File [prefix]
  (let [f (java.io.File/createTempFile prefix "")]
    (.delete f)
    (.mkdirs f)
    f))

(deftest the-host-caller-root-needs-a-project
  (testing "a cwd inside a manifest root resolves to that root"
    (let [root (tmp-dir! "carto-caller-root")
          sub  (io/file root "src")]
      (try
        (.mkdirs sub)
        (spit (io/file root ".hive-project.edn") (pr-str {:project-id "caller-fixture"}))
        (is (= (.getCanonicalPath root)
               (#'tools/caller-root (.getAbsolutePath sub))))
        (finally
          (io/delete-file (io/file root ".hive-project.edn") :silent)
          (.delete sub)
          (.delete root)))))
  (testing "a cwd under no worktree and no manifest answers nil"
    (let [bare (tmp-dir! "carto-caller-bare")]
      (try
        (is (nil? (#'tools/caller-root (.getAbsolutePath bare))))
        (finally (.delete bare))))))
