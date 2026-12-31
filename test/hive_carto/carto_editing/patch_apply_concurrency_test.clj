;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.patch-apply-concurrency-test
  "apply-patch! under concurrent carto edits: per-file locks keep both writes,
   compare-and-swap refuses a stale pre-image, rollback leaves other
   transactions' edits alone, and multi-file lock ordering cannot deadlock."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as sut])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent CountDownLatch TimeUnit]))

(def ^:private two-forms
  "(ns concurrency.fixture)\n\n(defn a [] 0)\n\n(defn b [] 0)\n")

(defn- temp-source!
  ([] (temp-source! two-forms))
  ([content]
   (let [d (.toFile (Files/createTempDirectory "patch-concurrency-"
                                               (make-array FileAttribute 0)))
         f (java.io.File. d "fixture.clj")]
     (.deleteOnExit d)
     (.deleteOnExit f)
     (spit f content)
     (.getCanonicalPath f))))

(defn- replace-op
  [file form value]
  (patch/carto-patch :patch/replace-form
                     {:qn       (str "concurrency.fixture/" form)
                      :file     file
                      :new-body (str "(defn " form " [] " value ")")}))

(deftest two-threads-editing-different-forms-of-one-file-both-land
  ;; Without the file lock a lost update shows in roughly 3 of 5 runs of 40
  ;; rounds (measured), so five runs make the check reliable.
  (dotimes [run 5]
    (let [file   (temp-source!)
          rounds 40
          start  (CountDownLatch. 1)
          worker (fn [form]
                   (future
                     (.await start)
                     (vec (for [i (range 1 (inc rounds))]
                            (:error (sut/apply-patch! (replace-op file form i) {}))))))
          ta     (worker "a")
          tb     (worker "b")]
      (.countDown start)
      (let [ea  (deref ta 60000 [:hung])
            eb  (deref tb 60000 [:hung])
            src (slurp file)]
        (testing (str "run " run)
          (is (every? nil? ea) (str "form a edits failed: " (remove nil? ea)))
          (is (every? nil? eb) (str "form b edits failed: " (remove nil? eb)))
          (is (str/includes? src (str "(defn a [] " rounds ")")) src)
          (is (str/includes? src (str "(defn b [] " rounds ")")) src))))))

(deftest a-stale-pre-image-is-refused-as-a-conflict
  (let [file     (temp-source!)
        planned  (fg/file-hash file)
        foreign  (str/replace two-forms "(defn b [] 0)" "(defn b [] :someone-else)")]
    (spit file foreign)
    (let [res (sut/apply-patch! (replace-op file "a" 1)
                                {:expected-hashes {file planned}})]
      (is (= :patch/conflict (:error res)))
      (is (= file (:file res)))
      (is (= [{:file file :expected-hash planned :actual-hash (fg/content-hash foreign)}]
             (:conflicts res)))
      (is (= foreign (slurp file)) "nothing was written"))
    (testing "the current pre-image is accepted"
      (let [res (sut/apply-patch! (replace-op file "a" 1)
                                  {:expected-hashes {file (str "sha256:" (fg/file-hash file))}})]
        (is (r/ok? res))
        (is (str/includes? (slurp file) "(defn a [] 1)"))))))

(deftest rollback-does-not-erase-a-later-transactions-edit
  (let [file    (temp-source!)
        before  (sut/snapshot-files! [file])
        first*  (sut/apply-patch! (replace-op file "a" 1) {})
        _second (sut/apply-patch! (replace-op file "b" 2) {})
        report  (sut/rollback-report! before (sut/post-images first*))]
    (is (r/ok? first*))
    (is (false? (:ok? report)))
    (is (= [file] (map :file (:conflicts report))))
    (is (= [] (:restored report)))
    (let [src (slurp file)]
      (is (str/includes? src "(defn a [] 1)"))
      (is (str/includes? src "(defn b [] 2)") "the later edit survives"))
    (testing "without an intervening edit the same rollback restores"
      (let [file2   (temp-source!)
            before2 (sut/snapshot-files! [file2])
            applied (sut/apply-patch! (replace-op file2 "a" 1) {})]
        (is (true? (sut/rollback! before2 (sut/post-images applied))))
        (is (= two-forms (slurp file2)))))))

(deftest an-in-transaction-rollback-leaves-a-foreign-write-in-place
  (let [file    (temp-source!)
        foreign (str/replace two-forms "(defn a [] 0)" "(defn a [] :editor)")
        res     (sut/apply-patch!
                 (replace-op file "a" 1)
                 {:post-verify (fn [_]
                                 (spit file foreign)
                                 (r/err :certificate/shortfall {}))})]
    (is (= :post-verify-failed (:error res)))
    (is (false? (:rollback-ok? res)))
    (is (= [file] (map :file (:rollback-conflicts res))))
    (is (= foreign (slurp file)))))

(deftest multi-file-transactions-in-opposite-order-do-not-deadlock
  (let [f1     (temp-source!)
        f2     (temp-source!)
        rounds 25
        start  (CountDownLatch. 1)
        tx     (fn [files i]
                 (patch/carto-patch :patch/concat
                                    {:patches (mapv #(replace-op % "a" i) files)}))
        worker (fn [files]
                 (future
                   (.await start)
                   (binding [fg/*lock-timeout-ms* 10000]
                     (vec (for [i (range rounds)]
                            (:error (sut/apply-patch!
                                     (tx files i)
                                     {:post-verify (fn [_] (Thread/sleep 2) (r/ok {}))})))))))
        t1     (worker [f1 f2])
        t2     (worker [f2 f1])]
    (.countDown start)
    (is (every? nil? (deref t1 60000 [:hung])))
    (is (every? nil? (deref t2 60000 [:hung])))))

(deftest a-locked-file-is-refused-loudly
  (let [file     (temp-source!)
        acquired (CountDownLatch. 1)
        release  (CountDownLatch. 1)
        holder   (future
                   (fg/with-file-locks [file]
                     (.countDown acquired)
                     (.await release 10 TimeUnit/SECONDS)))]
    (try
      (is (.await acquired 10 TimeUnit/SECONDS))
      (let [res (binding [fg/*lock-timeout-ms* 100]
                  (sut/apply-patch! (replace-op file "a" 1) {}))]
        (is (= :carto/file-locked (:error res)))
        (is (= file (:file res)))
        (is (= two-forms (slurp file))))
      (finally
        (.countDown release)
        (deref holder 10000 nil)))))

(deftest a-rollback-that-removes-a-created-file-reaps-its-index-rows
  ;; [CARTO-SCALE-T4c]: the isomorphism gate indexed the created file; once the
  ;; rollback deletes it, its rows and their edges must leave the index too.
  (let [kept    (temp-source!)
        removed (str (temp-source!) ".created-and-rolled-back.clj")
        swept   (atom nil)
        edges   (atom nil)
        indexed (atom [])]
    (with-redefs-fn {(requiring-resolve 'hive-carto.cartography.config/resolve-scan-scope)
                     (fn [scope] {:project-id (str "pid-of-" scope)})
                     (requiring-resolve 'hive-carto.cartography.reconcile/sweep-deleted-files!)
                     (fn [pid files] (reset! swept [pid files]) {:retracted-ids ["id-1" "id-2"]})
                     (requiring-resolve 'hive-carto.cartography.reconcile.edges/retract-node-edges!)
                     (fn [pid ids] (reset! edges [pid ids]) {:retracted 2})}
      (fn []
        (binding [sut/*restore-index!*
                  (fn [files scope]
                    (reset! indexed [files scope])
                    {:snippets 2 :updated-files 1 :errors [] :certified-files #{kept}})]
          (let [res (#'sut/reindex-restored! [kept removed] "demo")]
            (is (= [[kept] "demo"] @indexed) "a file still on disk is re-indexed")
            (is (= ["pid-of-demo" [removed]] @swept) "a removed file is reaped, not indexed")
            (is (= ["pid-of-demo" ["id-1" "id-2"]] @edges) "and so are its edges")
            (is (:ok? res))))))))
