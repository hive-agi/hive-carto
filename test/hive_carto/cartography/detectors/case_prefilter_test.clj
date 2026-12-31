;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.case-prefilter-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.detectors.case-ladder :as cl]))

(defn- rows [source]
  (cl/file-source->rows {:file "f.clj" :source source
                         :entries [{:qn "demo/f" :line 1}]}))

(deftest absent-and-misleading-case-text
  (doseq [source [nil "(defn f [x] (inc x))" "(defn f [x] \"case\")"
                  "(defn f [x] ; case\n (inc x))"
                  "(defn f [x] (showcase x))" "(defn f [x] :case)"
                  "(defn f [x] (clojure.core/case (:kind x) :a 1))"
                  "(defn broken [case"]]
    (testing (str source) (is (= [] (rows source))))))

(deftest nested-case-and-token-in-other-form
  (let [plain "(defn plain [x] (inc x))"
        ladder "(defn f [x] (let [y x] (case (:kind y) :a 1 :b 2 0)))"
        source (str "(ns demo)\n" plain "\n" ladder)
        es [{:qn "demo/plain" :line 2} {:qn "demo/f" :line 3}]
        result (cl/file-source->rows {:file "f.clj" :source source :entries es})]
    (is (= [(cl/source->row {:qn "demo/f" :file "f.clj" :line 3 :source ladder})]
           result))))

(defspec prefilter-preserves-single-form-semantics 100
  (prop/for-all [body (gen/elements
                      ["(inc x)" "\"case\"" "(showcase x)" "'case"
                       "(case (:kind x) :a 1 :b 2)"
                       "(let [y x] (case (:kind y) :a 1 0))"
                       "(case x :a 1)"
                       "(list '(case (:kind x) :a 1))"
                       "(case (:kind x) :a (case (:kind x) :b 2) 0)"])
                 prefix (gen/elements ["" "; case in comment\n" "; no ladder\n"])]
    (let [source (str "(defn f [x] " prefix body ")")
          expected (cl/source->row {:qn "demo/f" :file "f.clj" :line 1 :source source})]
      (= (if expected [expected] []) (rows source)))))
