;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.boundary-test
  "End-to-end boundary coverage on a TEMP subject copy: real inference, real
   aa/plan, real patch application — the result is KEPT, then the retained
   inverses restore the file byte-exact. Only ctx resolution is stubbed (the
   carto index is absent in cold CI); no live store is touched."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.action-algebra.infer]
            [hive-carto.cartography.worker-jvm]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.candidate.contract-density :as density]
            [hive-carto.candidate.mallify.boundary :as sut]
            [hive-carto.candidate.mallify.workload :as workload]
            [hive-carto.carto-editing.patch-apply :as pa]
            [hive-dsl.result :as r])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private subject-src
  (str "(ns mallify.fixture.subject)\n"
       "(defn dub [x] (* 2 x))\n"
       "(defn cat2 [a b] (str a b))\n"))

(def ^:dynamic *dir* nil)
(def ^:dynamic *subject* nil)

(defn- temp-subject-fixture
  [f]
  (let [dir  (.toFile (Files/createTempDirectory
                       "mallify-boundary-test"
                       (make-array FileAttribute 0)))
        file (io/file dir "subject.clj")]
    (try
      (spit file subject-src)
      (load-file (.getPath file))
      (binding [*dir*  (.getPath dir)
                *subject* (.getPath file)]
        (f))
      (finally
        (doseq [^java.io.File x (reverse (file-seq dir))]
          (.delete x))))))

(use-fixtures :each temp-subject-fixture)

(defn- stub-ctx-fn
  [file]
  (fn [qn]
    {:contract/target {:status :ready :file file :require {:ns "malli.core"}}
     :file-of {qn file}}))

(defn- fixture-workload
  []
  (workload/explicit-workload
   (fn []
     (let [dub  (resolve 'mallify.fixture.subject/dub)
           cat2 (resolve 'mallify.fixture.subject/cat2)]
       (dotimes [i 6] (dub (inc i)))
       (doseq [[a b] [["al" "pha"] ["be" "ta"]]] (cat2 a b))))))

(deftest mallify!-applies-and-keeps-then-inverses-restore
  (let [before-text (slurp *subject*)
        queue (:density/queue (density/abstention-map {:dirs [*dir*]}))
        rep   (sut/mallify! {:queue queue
                             :workload (fixture-workload)
                             :world-hash "boundary-test"
                             :apply? true
                             :reload? false
                             :dirs [*dir*]
                             :ctx-fn (stub-ctx-fn *subject*)})]
    (testing "both subjects were planned and applied"
      (is (= ["mallify.fixture.subject/cat2" "mallify.fixture.subject/dub"]
             (sort (:mallify/targets rep))))
      (is (= 2 (count (:mallify/planned rep))))
      (is (every? :mallify/applied? (:mallify/applied rep)))
      (is (every? #(= :applied (:mallify/apply-status %)) (:mallify/applied rep)))
      (is (empty? (:mallify/refused rep)))
      (is (empty? (:mallify/abstained rep))))
    (testing "the file KEEPS the installed contracts"
      (let [text (slurp *subject*)]
        (is (not= before-text text))
        (is (str/includes? text "malli.core/=> dub"))
        (is (str/includes? text "malli.core/=> cat2"))))
    (testing "density moved: 0/2 -> 2/2 in the measured dirs"
      (is (= 0 (get-in rep [:mallify/density-before :density/contracted])))
      (is (= 2 (get-in rep [:mallify/density-after :density/contracted])))
      (is (= 1.0 (get-in rep [:mallify/density-after :density/ratio]))))
    (testing "retained inverses restore the file byte-exact"
      (doseq [{:mallify/keys [inverse]} (reverse (:mallify/applied rep))]
        (is (some? inverse))
        (doseq [op (patch/flatten-patch inverse)]
          (pa/execute-op! op)))
      (is (= before-text (slurp *subject*))))))

(deftest mallify!-previews-by-default
  (let [before-text (slurp *subject*)
        queue (:density/queue (density/abstention-map {:dirs [*dir*]}))
        rep   (sut/mallify! {:queue queue
                             :workload (fixture-workload)
                             :ctx-fn (stub-ctx-fn *subject*)})]
    (is (false? (:mallify/apply? rep)))
    (is (= 2 (count (:mallify/planned rep))))
    (is (nil? (:mallify/applied rep)))
    (is (= before-text (slurp *subject*)) "preview must not touch the territory")))

(deftest mallify!-surfaces-workload-failure-and-unresolvable-targets
  (testing "a throwing workload is surfaced; targets abstain, nothing applies"
    (let [queue (:density/queue (density/abstention-map {:dirs [*dir*]}))
          rep   (sut/mallify! {:queue queue
                               :workload (workload/explicit-workload
                                          (fn [] (throw (ex-info "boom" {}))))
                               :apply? true
                               :ctx-fn (stub-ctx-fn *subject*)})]
      (is (= :infer/workload-threw (get-in rep [:mallify/workload-error :error])))
      (is (empty? (:mallify/planned rep)))
      (is (= #{{:reason :no-calls}}
             (set (vals (:mallify/abstained rep)))))))

  (testing "a namespace this JVM cannot load names the CLASSPATH, not the var —
            the remedies differ, so the two failures must not share a label"
    (let [rep (sut/mallify! {:queue [{:density/qn "no.such.ns/nope"
                                      :density/contracted? false}]
                             :workload (fixture-workload)
                             :ctx-fn (stub-ctx-fn *subject*)})
          ab  (get-in rep [:mallify/abstained "no.such.ns/nope"])]
      (is (= :mallify/scope-not-on-analysis-classpath (:error ab)))
      (is (= 'no.such.ns (:ns ab)))
      (is (string? (:analysis-jvm-dir ab)))))

  (testing "a namespace that IS loadable but has no such var stays unresolvable-var"
    (let [rep (sut/mallify! {:queue [{:density/qn "clojure.string/no-such-fn"
                                      :density/contracted? false}]
                             :workload (fixture-workload)
                             :ctx-fn (stub-ctx-fn *subject*)})]
      (is (= :mallify/unresolvable-var
             (get-in rep [:mallify/abstained "clojure.string/no-such-fn" :error])))))

  (testing "the report names the off-classpath namespaces once, with a remedy —
            an empty :planned otherwise reads as 'nothing to do'"
    (let [rep (sut/mallify! {:queue [{:density/qn "no.such.ns/nope"
                                      :density/contracted? false}
                                     {:density/qn "no.such.ns/other"
                                      :density/contracted? false}]
                             :workload (fixture-workload)
                             :ctx-fn (stub-ctx-fn *subject*)})
          off (:mallify/off-analysis-classpath rep)]
      (is (= ['no.such.ns] (:namespaces off)))
      (is (string? (:analysis-jvm-dir off)))
      (is (re-find #"static" (:remedy off)))))

  (testing "a resolvable scope reports no off-classpath block at all"
    (let [queue (:density/queue (density/abstention-map {:dirs [*dir*]}))
          rep   (sut/mallify! {:queue queue
                               :workload (fixture-workload)
                               :ctx-fn (stub-ctx-fn *subject*)})]
      (is (nil? (:mallify/off-analysis-classpath rep))))))

;; =============================================================================
;; Card [CARTO-SCALE-T5b]: nothing is resolved, wrapped, invoked or load-file'd
;; in the JVM the host serves every agent from.
;; =============================================================================

(deftest runtime-plan-decides-by-who-owns-the-image
  (testing "a dev or worker JVM owns its image: the runtime path runs"
    (is (= :run (:mode (sut/runtime-plan {:shared-jvm? false}))))
    (is (false? (:shared-jvm? (sut/runtime-plan {:shared-jvm? false})))))
  (testing "in the shared JVM a sweep to derive from means static instead"
    (is (= :static-fallback (:mode (sut/runtime-plan {:shared-jvm? true :dirs ["/x"]}))))
    (is (= :static-fallback (:mode (sut/runtime-plan {:shared-jvm? true :roots ["/x"]})))))
  (testing "in the shared JVM with nothing to derive from: refuse, never observe"
    (is (= :refuse (:mode (sut/runtime-plan {:shared-jvm? true}))))
    (is (= :refuse (:mode (sut/runtime-plan {:shared-jvm? true :dirs []})))))
  (testing "static evidence and an explicit in-process opt-in always run"
    (is (= :run (:mode (sut/runtime-plan {:shared-jvm? true :evidence :static}))))
    (is (= :run (:mode (sut/runtime-plan {:shared-jvm? true :in-process-ok? true})))))
  (testing "with no override the question goes to the host ports, not a guess"
    (with-redefs [hive-carto.cartography.worker-jvm/serving-jvm? (constantly true)]
      (is (true? (:shared-jvm? (sut/runtime-plan {})))))
    (with-redefs [hive-carto.cartography.worker-jvm/serving-jvm?
                  (fn [] (throw (ex-info "boom" {})))]
      (is (false? (:shared-jvm? (sut/runtime-plan {})))))))

(deftest in-a-shared-jvm-mallify-never-instruments-and-never-load-files
  (let [queue   (:density/queue (density/abstention-map {:dirs [*dir*]}))
        wrapped (atom [])]
    (testing "runtime evidence degrades to a source sweep: the targets are still
              driven, but no var is resolved, wrapped or invoked"
      (with-redefs [hive-carto.artisan.action-algebra.infer/with-recording
                    (fn [vars _thunk & _] (swap! wrapped into vars) (r/ok {}))]
        (let [rep (sut/mallify! {:queue queue
                                 :shared-jvm? true
                                 :workload (fixture-workload)
                                 :dirs [*dir*]
                                 :ctx-fn (stub-ctx-fn *subject*)})]
          (is (= :static (:mallify/evidence rep)))
          (is (= :shared-jvm (get-in rep [:mallify/degraded :reason])))
          (is (= :runtime (get-in rep [:mallify/degraded :from])))
          (is (= ["mallify.fixture.subject/cat2" "mallify.fixture.subject/dub"]
                 (sort (:mallify/targets rep))))
          (is (empty? @wrapped) "no var may be wrapped in the shared image"))))
    (testing "an applied patch is not load-file'd into the shared image"
      (let [loaded (atom [])
            ;; :in-process-ok? so real contracts get inferred and applied here;
            ;; the reload is what must still be withheld in a shared JVM.
            rep    (with-redefs [load-file (fn [f] (swap! loaded conj f) nil)]
                     (sut/mallify! {:queue queue
                                    :shared-jvm? true
                                    :in-process-ok? true
                                    :workload (fixture-workload)
                                    :apply? true
                                    :dirs [*dir*]
                                    :ctx-fn (stub-ctx-fn *subject*)}))]
        (is (= 2 (count (:mallify/applied rep))))
        (is (every? :mallify/applied? (:mallify/applied rep)))
        (is (= :shared-jvm (:mallify/reload-skipped rep)))
        (is (nil? (:mallify/reloaded rep)))
        (is (empty? @loaded))))
    (testing "no sweep to fall back to: a typed refusal naming the remedy"
      (let [res (sut/mallify! {:queue [{:density/qn "clojure.string/join"
                                        :density/contracted? false}]
                               :shared-jvm? true
                               :scope "hive-carto"
                               :workload (fixture-workload)
                               :ctx-fn (stub-ctx-fn *subject*)})]
        (is (r/err? res))
        (is (= :mallify/runtime-evidence-in-shared-jvm (:error res)))
        (is (re-find #"static" (:remedy res)))))))
