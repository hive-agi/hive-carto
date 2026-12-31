;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.query.load-guard-test
  "`query.load-guard`: the fail-closed verdicts `ns-facts/source-facts` adds."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.query.ns-facts :as nf]))

(defn- facts [s] (nf/source-facts s))

(deftest an-unmapped-load-is-dynamic
  (doseq [src ["(ns a (:require [clojure.core :as c])) (c/require 'x)"
               "(ns a) (#'require 'x)"
               "(ns a) (defmacro m [] `(require 'x))"
               "(ns a) (load-reader r)"
               "(ns a) (clojure.main/load-script \"x.clj\")"
               "(ns a) (Clojure/var \"clojure.core\" \"require\")"
               "(ns a) (def loader 'require)"]]
    (testing src (is (true? (:dynamic? (facts src)))))))

(deftest a-literal-load-stays-bounded
  (doseq [src ["(ns a (:require [b])) (require 'c)" "(ns a) (resolve 'b/x)" "(ns a) (defn f [x] (str x))"]]
    (testing src (is (false? (:dynamic? (facts src)))))))

(deftest every-ns-form-is-declared
  (is (= ["a.helper" "a.test"] (:nses (facts "(ns a.helper) (ns a.test)")))))

(deftest a-gate-with-no-path-literal-reads-all
  (doseq [src ["(ns a) (all-ns)" "(ns a) (file-seq (io/file (str \"s\" \"rc\")))"
               "(ns a) (java.io.File. (System/getProperty \"user.dir\"))"]]
    (testing src (is (true? (:reads-all? (facts src))))))
  (is (false? (:reads-all? (facts "(ns a) (file-seq (io/file \"src\"))"))))
  (is (true? (:opens-files? (facts "(ns a) (file-seq (io/file \"src\"))")))))
