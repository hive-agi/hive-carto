;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.cljel-reverse-munge-test
  "Regression: cljel cross-file call edges must survive when the callee def is
   indexed under its fully-munged runtime name (e.g. (cl-defun ns-foo …)) while
   the call site emits the SHORT name. reverse-munge-callee recovers the edge —
   RECALL-ONLY: it never fabricates one."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.cljel-analysis :as ca]
            [clojure.string :as str]))

(def ^:private qualify
  "The emitter's ns-qualify-name port. Uses the real clojure-elisp fn when that
   lib is on the classpath; otherwise a contract-faithful double, because
   hive-carto does not depend on clojure-elisp (the ns under test takes this
   fn as a parameter precisely so the dependency stays inverted)."
  (or (try (requiring-resolve 'clojure-elisp.emitter/ns-qualify-name)
           (catch Exception _ nil))
      (fn qualify-double
        ([nm env] (qualify-double nm env false))
        ([nm env private?]
         (let [mangle     #(-> (str %) (str/replace "." "-") (str/replace "/" "-"))
               current-ns (:ns env)
               separator  (if private? "--" "-")
               mangled    (mangle nm)
               clean      (if (and private? (str/starts-with? mangled "-"))
                            (subs mangled 1)
                            mangled)]
           (if (and current-ns (not= current-ns 'user))
             (str (mangle current-ns) separator clean)
             mangled))))))

(deftest reverse-munge-recovers-bare-full-name-def
  (testing "short callee remaps to the ns-prefixed def name when it exists"
    (is (= '{:callee-ns hive-mcp-swarm-tasks :callee-fn hive-mcp-swarm-tasks-dispatch}
           (ca/reverse-munge-callee qualify
             '{hive-mcp-swarm-tasks {hive-mcp-swarm-tasks-dispatch {}}}
             {:callee-ns 'hive-mcp-swarm-tasks :callee-fn 'dispatch})))))

(deftest reverse-munge-strips-leading-dash-private
  (testing "a leading-dash private callee recovers the plain def name"
    (is (= '{:callee-ns olympus-ui :callee-fn find-hive-mcp-repl}
           (ca/reverse-munge-callee qualify
             '{olympus-ui {find-hive-mcp-repl {}}}
             {:callee-ns 'olympus-ui :callee-fn '-find-hive-mcp-repl})))))

(deftest reverse-munge-recall-only-no-fabrication
  (testing "a plain hit is left unchanged"
    (is (= '{:callee-ns ns1 :callee-fn foo}
           (ca/reverse-munge-callee qualify '{ns1 {foo {}}}
             {:callee-ns 'ns1 :callee-fn 'foo}))))
  (testing "an unknown ns (not in scan) is left unchanged — no fabricated edge"
    (is (= '{:callee-ns unknown :callee-fn bar}
           (ca/reverse-munge-callee qualify '{} {:callee-ns 'unknown :callee-fn 'bar}))))
  (testing "no matching def in a known ns → unchanged"
    (is (= '{:callee-ns ns1 :callee-fn nope}
           (ca/reverse-munge-callee qualify '{ns1 {foo {}}}
             {:callee-ns 'ns1 :callee-fn 'nope})))))
