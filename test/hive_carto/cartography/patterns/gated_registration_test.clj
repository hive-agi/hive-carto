;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.patterns.gated-registration-test
  ":gated-registration, the addon gate audit that used to live in hive-emacs
   dev (addon_gate_audit.clj), run the way `carto patterns-run` runs it and
   through the hive-system pattern registry as :carto/gated-registration."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.patterns.builtin :as builtin]
            [hive-carto.cartography.patterns.core :as pcore]
            [hive-carto.cartography.patterns.system]
            [hive-system.pattern.core :as pattern])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *project-root* nil)

(def ^:private direct-src
  (str "(ns fix.direct)\n"
       "(defn init! []\n"
       "  (when (bridge/ready?)\n"
       "    (do (log 1) (registry/register-tool! :x))))\n"))

(def ^:private aliased-src
  (str "(ns fix.aliased)\n"
       "(defn init! []\n"
       "  (let [ok (emacs/connected? conn)]\n"
       "    (when ok\n"
       "      (cider-tool/contribute! registry))))\n"))

(def ^:private clean-src
  (str "(ns fix.clean)\n"
       "(defn init! []\n"
       "  (registry/register-tool! :x)\n"
       "  (when (bridge/ready?) (println \"register-tool!\")))\n"))

(defn- write-fixture! [root rel content]
  (let [f (io/file root rel)]
    (io/make-parents f)
    (spit f content)))

(defn- temp-project-fixture [f]
  (let [dir (.toFile (Files/createTempDirectory "gated-registration-test"
                                                (make-array FileAttribute 0)))]
    (try
      (write-fixture! dir "deps.edn" (pr-str {:paths ["src"]}))
      (write-fixture! dir "src/fix/direct.clj" direct-src)
      (write-fixture! dir "src/fix/aliased.clj" aliased-src)
      (write-fixture! dir "src/fix/clean.clj" clean-src)
      (binding [*project-root* (.getPath dir)]
        (f))
      (finally
        (doseq [^java.io.File x (reverse (file-seq dir))]
          (.delete x))))))

(use-fixtures :each temp-project-fixture)

(defn- hit-files [run]
  (into #{} (map #(.getName (io/file (str (:file %))))) (:hits run)))

(deftest gated-registration-is-a-builtin
  (is (some #(= :gated-registration (:key %)) builtin/builtins))
  (is (= :structural (:kind (pcore/get-pattern :gated-registration)))))

(deftest patterns-run-finds-direct-and-aliased-gates
  (let [run (pcore/run-pattern :gated-registration {:scope *project-root*})]
    (is (= :structural (:kind run)))
    (is (= #{"direct.clj" "aliased.clj"} (hit-files run))
        "an unconditional registration and a probe-gated println are not gates")
    (is (every? #(= :gated-registration (:pattern %)) (:hits run)))))

(deftest registry-projection-answers-the-audit-questions
  (testing "direct probe, registration nested inside a branch"
    (is (= {:ok true} (pattern/match? :carto/gated-registration direct-src))))
  (testing "aliased probe whose local name says nothing about readiness"
    (is (= {:ok true} (pattern/match? :carto/gated-registration aliased-src)))
    (is (= {:ok false} (pattern/match? :carto/addon-probe-gate aliased-src))
        "the case :addon-probe-gate cannot see, which is why this rule exists"))
  (testing "no gate"
    (is (= {:ok false} (pattern/match? :carto/gated-registration clean-src)))
    (is (= {:ok false} (pattern/match? :carto/gated-registration
                                       "(when (bridge-ready?) (println :x))")))))
