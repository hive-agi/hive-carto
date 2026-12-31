;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.move-forms-repoint-test
  "SCHEMA-1C/W3: a contract written in a SIBLING file is repointed at the
   subject's new namespace, never relocated into the target and never left
   naming a namespace the subject has left."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.move-forms :as mf]))

(def ^:private repoint-text #'mf/repoint-satellite-text)
(def ^:private repoint! #'mf/step-repoint-satellites!)

;; ---------------------------------------------------------------------------
;; repoint-satellite-text
;; ---------------------------------------------------------------------------

(deftest repoint-retargets-the-subject-whatever-its-spelling
  (testing "an aliased subject is retargeted, fully qualified"
    (is (= "(m/=> shop.c/normalize [:=> [:cat :string] :string])"
           (repoint-text "(m/=> a/normalize [:=> [:cat :string] :string])"
                         "shop.c" "normalize"))))
  (testing "a bare subject is retargeted the same way — one rule, one spelling"
    (is (= "(m/=> shop.c/normalize [:=> [:cat :string] :string])"
           (repoint-text "(m/=> normalize [:=> [:cat :string] :string])"
                         "shop.c" "normalize"))))
  (testing "a fully-qualified subject is retargeted, not double-qualified"
    (is (= "(s/fdef shop.c/total :args (s/cat :x int?))"
           (repoint-text "(s/fdef shop.b/total :args (s/cat :x int?))"
                         "shop.c" "total")))))

(deftest repoint-leaves-the-schema-body-alone
  (testing "only the subject child is rewritten — a same-named key inside the
           schema is not a subject and must survive"
    (let [out (repoint-text "(m/=> normalize [:=> [:cat [:map [:normalize :string]]] :any])"
                            "shop.c" "normalize")]
      (is (str/starts-with? out "(m/=> shop.c/normalize"))
      (is (str/includes? out "[:normalize :string]")
          "the map key named like the subject is untouched"))))

(deftest repoint-returns-the-original-when-it-cannot-parse
  (testing "unparseable text round-trips rather than becoming malformed output"
    (is (= "(m/=> broken" (repoint-text "(m/=> broken" "shop.c" "x")))))

;; ---------------------------------------------------------------------------
;; step-repoint-satellites!
;; ---------------------------------------------------------------------------

(defn- tmp-file!
  [contents]
  (let [f (doto (java.io.File/createTempFile "mf-repoint-" ".clj") .deleteOnExit)]
    (spit f contents)
    (.getAbsolutePath f)))

(def ^:private sibling-src
  (str "(ns shop.b\n  (:require [malli.core :as m]\n            [shop.a :as a]))\n\n"
       "(m/=> a/normalize [:=> [:cat :string] :string])\n\n"
       "(defn own [x] x)\n\n"
       "(m/=> own [:=> [:cat :any] :any])\n"))

(deftest step-repoints-only-the-moved-subjects-contract
  (let [path (tmp-file! sibling-src)
        res  (repoint! {:file path
                        :target-ns "shop.c"
                        :satellites [{:qn "shop.a/normalize"
                                      :subject "normalize"
                                      :text "(m/=> a/normalize [:=> [:cat :string] :string])"}]})
        out  (slurp path)]
    (testing "the step reports success and how much it rewrote"
      (is (= 1 (get-in res [:ok :repointed])))
      (is (nil? (:error res))))
    (testing "the moved subject's contract now names its NEW namespace"
      (is (str/includes? out "(m/=> shop.c/normalize"))
      (is (not (str/includes? out "a/normalize"))))
    (testing "the sibling keeps its OWN contract and its own code"
      (is (str/includes? out "(m/=> own "))
      (is (str/includes? out "(defn own [x] x)")))
    (testing "the contract stays in the sibling — it is repointed, not moved"
      (is (str/includes? out "(ns shop.b")))))

(deftest step-repoint-fails-loud-on-an-unreadable-file
  (let [res (repoint! {:file "/nonexistent/shop/b.clj"
                       :target-ns "shop.c"
                       :satellites [{:qn "shop.a/f" :subject "f" :text "(m/=> a/f :any)"}]})]
    (is (= :repoint-schemas-failed (:error res))
        "a file it cannot rewrite is an error the pipeline rolls back on, not a silent skip")))
