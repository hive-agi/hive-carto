;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.cljel-indexing-test
  "Carto must treat .cljel as a first-class citizen: its elisp/ClojureElisp
   definition macros (cl-defun/defvar/…) name top-level forms, and ns-less
   runtime sources get a deterministic path-derived pseudo-namespace so they
   are scanned + qn-addressable. Guards the cljel-def-vocab + ns-synthesis fix."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-shape.parse.tokens :as tokens]
            [hive-shape.parse :as parse]
            [hive-carto.cartography.scan :as scan]))

(deftest cljel-def-vocabulary-classified
  (testing "elisp/cljel def heads are members of the shared def-form set"
    (is (contains? tokens/def-forms 'cl-defun))
    (is (contains? tokens/def-forms 'defvar))
    (is (contains? tokens/def-forms 'defalias))
    (is (contains? tokens/def-forms 'define-minor-mode))
    ;; plain clojure vocabulary is unchanged
    (is (contains? tokens/def-forms 'defn)))
  (testing "classify-form-type maps each cljel head to its own keyword"
    (is (= :cl-defun (tokens/classify-form-type 'cl-defun)))
    (is (= :defvar   (tokens/classify-form-type 'defvar)))
    (is (= :defconst (tokens/classify-form-type 'defconst)))
    (is (= :defn     (tokens/classify-form-type 'defn)))
    (is (= :other    (tokens/classify-form-type 'not-a-def)))))

(deftest cljel-forms-surface-in-outline
  (testing "cl-defun/defvar/defconst forms are named + typed in file-outline"
    (let [src "(cl-defun clel-get (coll key) key)\n(defvar my-var 42)\n(defconst my-const 7)"
          by-name (->> (parse/file-outline src)
                       :forms
                       (map (juxt :name :type))
                       (into {}))]
      (is (= :cl-defun (get by-name "clel-get")))
      (is (= :defvar   (get by-name "my-var")))
      (is (= :defconst (get by-name "my-const"))))))

(deftest cljel-file->ns-synthesis
  (let [dir  (str (java.nio.file.Files/createTempDirectory
                   "cljel-nsof"
                   (into-array java.nio.file.attribute.FileAttribute [])))
        proj (str dir "/proj")
        rt   (str proj "/resources/clojure-elisp/runtime.cljel")
        core (str proj "/src/demo/core.cljel")]
    (io/make-parents (io/file rt))
    (io/make-parents (io/file core))
    (spit rt   ";; No (ns ...) form — runtime fns must not be prefixed.\n(cl-defun clel-nth (coll n) (elt coll n))\n")
    (spit core "(ns demo.core)\n(defn f [x] x)\n")
    (testing "ns-less .cljel gets a path-derived pseudo-namespace (source root stripped)"
      (is (= "clojure-elisp.runtime" (scan/cljel-file->ns rt proj))))
    (testing "a real (ns ...) wins over synthesis (line-anchored, not comment-matched)"
      (is (= "demo.core" (scan/cljel-file->ns core proj))))))

(defn scan-temp-source-ns
  "Exercise fs-walk namespace derivation with an isolated on-disk source file."
  [[relative source]]
  (let [dir (str (java.nio.file.Files/createTempDirectory
                  "carto-nested-ns"
                  (into-array java.nio.file.attribute.FileAttribute [])))
        file (str dir "/" relative)]
    (io/make-parents (io/file file))
    (spit file source)
    (scan/cljel-file->ns file dir)))

(deftrifecta nested-source-root-namespace
  scan-temp-source-ns
  {:golden-path "test/golden/cartography/cljel-nested-source-root.edn"
   :cases {:metadata ["typed/clj.analyzer/test/typed_test/clj/analyzer/property_test.cljr"
                      "(ns ^:typed.clojure typed-test.clj.analyzer.property-test)\n"]
           :nested ["typed/clj.analyzer/test/typed_test/clj/analyzer/property_test.cljr"
                    ";; ns-less\n(def ast 1)\n"]
           :declared ["src/demo/core.clj" "(ns demo.core)\n"]
           :cljel ["resources/clojure_elisp/runtime.cljel" "(cl-defun f () 1)\n"]}
   :gen (gen/elements [["module/test/acme_demo/foo_bar.cljr" ";; no ns\n"]
                       ["src/acme_demo/foo_bar.clj" ";; no ns\n"]])
   :pred (fn [ns-name] (= "acme-demo.foo-bar" ns-name))
   :num-tests 30
   :mutations [["project-prefix" (fn [_] "typed.clj.analyzer.test.typed_test.clj.analyzer.property_test")]
               ["raw-underscores" (fn [_] "acme_demo.foo_bar")]]})
