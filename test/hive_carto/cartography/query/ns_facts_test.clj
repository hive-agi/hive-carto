;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.query.ns-facts-test
  "`query.ns-facts/source-facts`: what impact-tests reads out of one source
   text. Each case is a load the selector must see, or a change it must
   answer run-all for (round-3 review F1-F5)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.impact-tests :as h]
            [hive-carto.cartography.query.impact-tests :as it]
            [hive-carto.cartography.query.ns-facts :as sut]))

(defn- reqs [src] (:requires (sut/source-facts src)))

(deftest f1-reader-conditional-ns-clauses-and-macro-requires
  (testing "a WHOLE-CLAUSE #? keeps both branches"
    (is (= #{"x.y" "z.w"} (reqs "(ns a.b #?(:clj (:require [x.y]) :cljs (:require [z.w])))"))))
  (testing "a splicing #?@ clause list"
    (is (= #{"x.y" "u.v"} (reqs "(ns a.b #?@(:clj [(:require [x.y]) (:use [u.v])]))"))))
  (testing "a #? inside a :require body"
    (is (= #{"x.y" "z.w"} (reqs "(ns a.b (:require #?(:clj [x.y] :cljs [z.w])))"))))
  (testing ":require-macros and :use-macros"
    (is (= #{"m.n" "p.q" "u.v"} (reqs "(ns a.b (:require-macros [m.n]) (:use-macros [u.v]) (:require [p.q]))"))))
  (testing "prefix lists, and a string (JS) lib names nothing"
    (is (= #{"acme.a" "acme.b.c"} (reqs "(ns a.b (:require [acme a [b c]] [\"react\" :as r]))"))))
  (testing ":import, also inside a #?"
    (is (= #{"acme.Main" "java.util.UUID"}
           (:imports (sut/source-facts "(ns a.b #?(:clj (:import [acme Main] java.util.UUID)))"))))))

(deftest f2-load-calls-anywhere-in-the-file
  (testing "quoted-symbol targets of requiring-resolve, resolve, require, use"
    (let [f (sut/source-facts (str "(ns d)\n(use-fixtures :once (requiring-resolve 'acme.fx/f))\n"
                                   "(defn g [] ((resolve 'acme.r/x)) (require '[k.l :as l]) (use 'm.n))"))]
      (is (= #{"acme.fx" "acme.r" "k.l" "m.n"} (:requires f)))
      (is (false? (:dynamic? f)))))
  (testing "a literal load path names the namespace it loads"
    (is (= #{"acme.impl" "x.y-z"} (reqs "(in-ns 'acme.loader) (load \"impl\") (load \"/x/y_z\")"))))
  (testing "a non-literal target marks the file dynamic"
    (doseq [src ["(ns d) (defn g [s] (requiring-resolve s))"
                 "(ns d) (defn g [s] (require s))"
                 "(ns d) (defn g [p] (load p))"]]
      (is (true? (:dynamic? (sut/source-facts src))) src)))
  (testing "quoted data is not a call"
    (is (= #{} (reqs "(ns d) (def x '(require 'not.loaded))")))))

(deftest f3-classes-a-file-defines-and-the-ns-an-import-names
  (let [f (sut/source-facts "(ns acme.main (:gen-class :name acme.Main)) (defrecord R []) (deftype T [])")]
    (is (= #{"acme.Main" "acme.main.R" "acme.main.T"} (:classes f))))
  (is (= #{"acme_x.core.Thing"} (:classes (sut/source-facts "(ns acme-x.core) (defrecord Thing [])"))))
  (is (= #{"acme.Main_"} (:classes (sut/source-facts "(ns acme.Main_ (:gen-class))"))))
  (let [scan {"m.clj" {:ns "acme.main" :classes #{"acme.Main"}}
              "r.clj" {:ns "acme.rec" :classes #{"acme.rec.R"}}}]
    (is (= ["acme.main" "acme.rec" "acme.pkg"]
           (h/import-nses (h/class-index scan) #{"acme.main" "acme.rec" "acme.pkg"}
                          ["acme.Main" "acme.rec.R" "acme.pkg.Other" "java.util.UUID"])))))

(deftest f4-global-files
  (doseq [f ["src/data_readers.clj" "src/data_readers.cljc" "dev/user.clj" "test/user.clj"
             "resources/tpl/sample.clj" "test-resources/x/y.cljc"]]
    (is (it/global-file? f) f))
  (doseq [f ["src/acme/user.clj.edn" "src/acme/core.clj" "resources/rules.edn" "src/acme/resources.clj"]]
    (is (not (it/global-file? f)) f)))

(deftest f5-in-ns-is-unquoted
  (is (= "acme.loader" (:ns (sut/source-facts "(in-ns 'acme.loader)\n(load \"impl\")"))))
  (is (= "acme.loader" (sut/unquote-ns "(quote acme.loader)")))
  (is (= "a.b" (sut/unquote-ns "a.b"))))
