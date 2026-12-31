;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.mallify-test
  "Facade coverage: target resolution, the workload-strategy registry seam,
   and preview-by-default. Filesystem fixtures live in a per-run temp root;
   the registry is snapshot/restored so a test registration never leaks."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.candidate.mallify.boundary :as boundary]
            [hive-carto.candidate.mallify.registry :as registry]
            [hive-carto.candidate.mallify.workload :as workload]
            [hive-carto.cartography.handlers.mallify :as sut]
            [hive-dsl.result :as r])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private subject-src
  (str "(ns mallify.handler.fixture)\n"
       "(defn trip [x] (* 3 x))\n"))

(def ^:dynamic *dir* nil)
(def ^:dynamic *subject* nil)

(defn- temp-subject-fixture
  [f]
  (let [dir  (.toFile (Files/createTempDirectory
                       "mallify-handler-test"
                       (make-array FileAttribute 0)))
        file (io/file dir "subject.clj")]
    (try
      (spit file subject-src)
      (load-file (.getPath file))
      (binding [*dir* (.getPath dir) *subject* (.getPath file)]
        (f))
      (finally
        (doseq [^java.io.File x (reverse (file-seq dir))]
          (.delete x))))))

(defn- registry-isolation-fixture
  [f]
  (let [before (registry/registered)]
    (try
      (f)
      (finally
        (doseq [s (remove (set before) (registry/registered))]
          (registry/deregister! s))))))

(use-fixtures :each temp-subject-fixture registry-isolation-fixture)

(deftest command-and-schema-are-wired
  (let [handlers @(requiring-resolve 'hive-carto.cartography.tools/handlers)
        schemas  @(requiring-resolve 'hive-carto.cartography.op-schemas/schemas)]
    (is (contains? handlers "mallify"))
    (is (ifn? (get handlers "mallify")))
    (is (contains? schemas :carto/mallify-args))))

(deftest explicit-qns-win-over-the-density-queue
  (is (= [{:density/qn "a/b" :density/contracted? false}
          {:density/qn "c/d" :density/contracted? false}]
         (sut/explicit-queue ["a/b" "" nil "c/d"])))
  (is (nil? (sut/explicit-queue [])))
  (is (= ["a/b"] (mapv :density/qn (sut/resolve-queue {:qns ["a/b"] :paths [*dir*]})))))

(deftest resolve-queue-falls-back-to-the-scope-scan
  (is (= ["mallify.handler.fixture/trip"]
         (mapv :density/qn (sut/resolve-queue {:paths [*dir*]}))))
  (testing "no qns and no resolvable roots yields nothing to drive"
    (is (nil? (sut/resolve-queue {:scope "no-such-project-xyz"})))))

(deftest a-budgeted-queue-scan-is-reported-partial-with-its-continuation
  (spit (io/file *dir* "other.clj") "(ns mallify.handler.other)\n(defn quad [x] (* 4 x))\n")
  (let [{:keys [ok]} (sut/run-params {:paths [*dir*] :max-files 1 :with-callers? false})
        p (:density-partial ok)]
    (is (= 1 (:max-files ok)) "the scan bound reaches the driver's before/after summaries")
    (is (= 1 (get-in p [:coverage :files-scanned])))
    (is (= "mallify" (get-in p [:next :command])))
    (is (= [(str *dir* "/subject.clj")] (get-in p [:next :paths]))
        "the continuation names exactly the file the bounded scan did not read"))
  (testing "an unbounded scan carries no partial marker"
    (is (nil? (:density-partial (:ok (sut/run-params {:paths [*dir*] :with-callers? false})))))))

(deftest run-params-defaults-are-preview-and-none
  (let [{:keys [ok]} (sut/run-params {:paths [*dir*]})]
    (is (false? (:apply? ok)))
    (is (true? (:reload? ok)))
    (is (= 5 (:top ok)))
    (is (satisfies? workload/IWorkload (:workload ok))))
  (testing "an unknown strategy refuses and names what is registered"
    (let [res (sut/run-params {:paths [*dir*] :strategy "no-such-strategy"})]
      (is (r/err? res))
      (is (= :mallify/unknown-workload (:error res)))
      (is (contains? (set (:registered res)) "none"))))
  (testing "unresolvable targets refuse rather than scanning the cwd"
    (is (= :mallify/unresolvable-targets
           (:error (sut/run-params {:scope "no-such-project-xyz"}))))))

(deftest registry-is-the-ocp-seam-for-workloads
  (registry/register! "test-strategy"
                      (fn [_] (r/ok (workload/explicit-workload
                                     (fn [] ((resolve 'mallify.handler.fixture/trip) 7))))))
  (is (contains? (set (registry/registered)) "test-strategy"))
  (let [{:keys [ok]} (sut/run-params {:paths [*dir*] :strategy "test-strategy"})]
    (is (satisfies? workload/IWorkload (:workload ok))))
  (testing "a throwing builder is a typed refusal"
    (registry/register! "boom" (fn [_] (throw (ex-info "no" {}))))
    (is (= :mallify/workload-builder-threw
           (:error (registry/build {:strategy "boom"}))))))

(deftest handler-previews-and-does-not-touch-the-territory
  (let [before (slurp *subject*)
        {:keys [type text]} (sut/handle-mallify {:paths [*dir*]})]
    (is (= "text" type))
    (is (str/includes? text "\"mallify\""))
    (is (= before (slurp *subject*)))
    (testing "the none strategy abstains rather than inventing calls"
      (is (str/includes? text "no-calls"))))
  (testing "an unresolvable request is a loud error item"
    (let [{:keys [text]} (sut/handle-mallify {:scope "no-such-project-xyz"})]
      (is (str/includes? text "unresolvable-targets")))))

(defn- register-fixture-workload!
  []
  (registry/register! "fixture"
                      (fn [_] (r/ok (workload/explicit-workload
                                     (fn []
                                       (let [trip (resolve 'mallify.handler.fixture/trip)]
                                         (dotimes [i 5] (trip (inc i))))))))))

(deftest handler-applies-when-asked
  (register-fixture-workload!)
  (let [before (slurp *subject*)
        {:keys [text]} (sut/handle-mallify
                        {:paths [*dir*]
                         :strategy "fixture"
                         :apply? true
                         :reload? false
                         ;; in-process seam: no carto index in a cold JVM, so
                         ;; the territory facts are injected the way the
                         ;; boundary suite injects them.
                         :ctx-fn (fn [qn]
                                   {:contract/target {:status :ready
                                                      :file *subject*
                                                      :require {:ns "malli.core"}}
                                    :file-of {qn *subject*}})})]
    (is (str/includes? text "applied"))
    (let [after (slurp *subject*)]
      (is (not= before after))
      (is (str/includes? after "=> trip")))))

(deftest fix3-density-before-and-after-measure-the-whole-scope
  ;; Review 20261204184633-45928f9b fix 3: the target queue may come from a
  ;; bounded (partial) scan, but the before/after summaries carry no partial
  ;; mark, so they must cover every file, as staging's did.
  (register-fixture-workload!)
  (spit (io/file *dir* "other.clj") "(ns mallify.handler.other)\n(defn quad [x] (* 4 x))\n")
  (let [{:keys [ok]} (sut/run-params
                      {:paths [*dir*] :max-files 1 :with-callers? false
                       :strategy "fixture" :apply? true :reload? false
                       :ctx-fn (fn [qn]
                                 {:contract/target {:status :ready
                                                    :file *subject*
                                                    :require {:ns "malli.core"}}
                                  :file-of {qn *subject*}})})
        report (boundary/mallify! ok)]
    (is (some? (:density-partial ok)) "the queue scan itself was bounded")
    (is (= 2 (:density/forms (:mallify/density-before report)))
        "before covers both files, not the 1 the queue scan read")
    (is (= 2 (:density/forms (:mallify/density-after report))))
    (is (= (:density/forms (:mallify/density-before report))
           (:density/forms (:mallify/density-after report)))
        "before and after measure the same file set")))

(deftest unresolvable-territory-refuses-instead-of-installing
  (testing "no carto index and no injected ctx -> typed refusal, file untouched"
    (register-fixture-workload!)
    (let [before (slurp *subject*)
          {:keys [text]} (sut/handle-mallify {:paths [*dir*]
                                              :strategy "fixture"
                                              :apply? true
                                              :reload? false})]
      (is (str/includes? text "no-patch"))
      (is (str/includes? text "\"planned\":[]"))
      (is (= before (slurp *subject*))))))
