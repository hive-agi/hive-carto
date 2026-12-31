;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.action-fixture-golden-test
  "Code-start -> code-end golden tests for the action algebra.

   Each case under test/golden/action-algebra/cases/<verb>/<case>/ pins a
   reproducible control point: a before/ source tree + an Action (plan.edn)
   lower to a CartoPatch which, applied, must reproduce the golden after/
   source tree byte-for-byte. The lowered patch is also snapshotted to
   patch.edn as a cheaper inner assertion.

   These double as RED-test specs (author before/ + plan.edn, run, review
   the generated after/ to confirm it is the intended end state) and as
   regression goldens (a drift in the plan->patch->apply loop turns the
   case RED).

   Regenerate goldens after an intentional change:
     UPDATE_GOLDEN=true <test-runner>
   then review the after/ and patch.edn diffs in git."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [hive-dsl.result :as r]
            [hive-test.golden :as golden]
            [hive-carto.artisan.action-algebra.fixture :as fix]))

(def ^:private cases-root
  ;; The cases live under test/golden/action-algebra/cases, which the test
  ;; runner exposes on the classpath as `golden/action-algebra/cases`.
  ;; Resolve through the classpath so discovery is independent of the JVM's
  ;; working directory (a shared nREPL may run from a sibling project's cwd),
  ;; falling back to the project-relative path for a plain `clojure -X:test`.
  (or (some-> (io/resource "golden/action-algebra/cases") .getPath)
      "test/golden/action-algebra/cases"))

(def ^:private update-mode?
  (= "true" (System/getenv "UPDATE_GOLDEN")))

(defn- case-dirs
  "Every directory under cases-root that holds a plan.edn, sorted by path."
  [root]
  (let [base (io/file root)]
    (when (.exists base)
      (->> (file-seq base)
           (filter #(and (.isDirectory ^java.io.File %)
                         (.exists (io/file % "plan.edn"))))
           (sort-by #(.getPath ^java.io.File %))))))

(defn- assert-tree-golden!
  "Mirror golden/assert-golden semantics for a SOURCE TREE on disk — the
   `after/` tree is the blessed 'write answer'.

   Missing after/ or UPDATE_GOLDEN -> (re)write the answer from the produced
   tree, pass (clean up after/ + rerun to regenerate). Otherwise compare the
   produced {rel content} map against after/ file by file; on ANY mismatch the
   actual produced tree is dumped to <case>/out/ so the result can be SEEN
   (the transform ran in a temp dir that is already gone)."
  [case-path produced]
  (let [after-dir (io/file case-path "after")]
    (if (or update-mode? (not (.exists after-dir)))
      (do (fix/rm-rf! after-dir)
          (fix/write-tree! after-dir produced)
          (is true (str "Answer written: " after-dir)))
      (let [expected (fix/slurp-tree after-dir)]
        (when-not (= expected produced)
          (let [out (io/file case-path "out")]
            (fix/rm-rf! out)
            (fix/write-tree! out produced)))
        (is (= (set (keys expected)) (set (keys produced)))
            (str "File-set mismatch vs " after-dir " (actual in " case-path "/out/)"
                 "\n  UPDATE_GOLDEN=true to re-bless."))
        (doseq [rel (sort (set/intersection (set (keys expected)) (set (keys produced))))]
          (is (= (get expected rel) (get produced rel))
              (str "End-source mismatch: " rel
                   "\n  actual: " case-path "/out/" rel
                   "\n  UPDATE_GOLDEN=true to re-bless.")))))))

(defn- run-and-assert! [^java.io.File case-dir]
  (let [path   (.getPath case-dir)
        label  (.getName case-dir)
        result (fix/run-case path)
        {:keys [patch-error need]} (:expect result)]
    (testing label
      ;; 1. Every plan is a valid verdict. Most compile + apply; a fixture can
      ;; explicitly pin a safe refusal instead of pretending an unsafe patch
      ;; is executable (for example, a missing move destination).
      (is (r/ok? (:plan result))
          (str label ": aac/plan returned an error: " (:plan result)))
      (if patch-error
        (do
          (is (nil? (get-in result [:plan :ok :patch]))
              (str label ": refused plan must not expose a patch"))
          (is (= patch-error (get-in result [:plan :ok :patch-status :error]))
              (str label ": unexpected refusal"))
          (is (= need (get-in result [:plan :ok :patch-status :need]))
              (str label ": unexpected missing fact"))
          (is (nil? (:apply result))
              (str label ": refused plan must not apply")))
        (do
          (is (= :compiled (get-in result [:plan :ok :patch-status]))
              (str label ": patch did not compile"))
          (when-let [a (:apply result)]
            (is (r/ok? a) (str label ": apply-patch! failed: " a)))))
      ;; 2. inner snapshot — the lowered CartoPatch projection.
      (golden/assert-golden (str path "/patch.edn") (:patch-proj result))
      ;; 3. headline golden — the END source tree (the "write answer").
      (assert-tree-golden! path (:after result)))))

(deftest action-fixtures-reproduce-golden-source
  (let [dirs (case-dirs cases-root)]
    (is (seq dirs)
        (str "No fixture cases found under " cases-root
             " — author before/ + plan.edn to add one."))
    (doseq [d dirs]
      (run-and-assert! d))))
