;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-apply-run-transaction-test
  "Characterisation of the patch transaction engine behind `apply-patch!`:
   the exact ok payload and err shapes of every branch, and the on-disk state
   each leaves. Literal fixture files in a fresh temp dir; the verification,
   baseline and index-recovery ports are bound, nothing is redefined."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.iso-baseline :as baseline]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as pa])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent CountDownLatch TimeUnit]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private src
  "(ns rtx.fixture)\n\n(defn alpha [] 1)\n\n(defn beta [] 2)\n")

(defn- temp-dir!
  "Fresh canonical temp directory path."
  []
  (.getCanonicalPath
   (.toFile (Files/createTempDirectory "run-tx-" (make-array FileAttribute 0)))))

(defn- fixture!
  "Write `src` to fixture.clj under a fresh temp dir. -> [dir file]"
  []
  (let [dir  (temp-dir!)
        file (str dir "/fixture.clj")]
    (spit file src)
    [dir file]))

(defn- delete-tree! [path]
  (let [f (io/file path)]
    (when (.isDirectory f)
      (doseq [c (.listFiles f)] (delete-tree! (.getPath c))))
    (.delete f)))

(defn- replace-op [file form value]
  (patch/carto-patch :patch/replace-form
                     {:qn       (str "rtx.fixture/" form)
                      :file     file
                      :new-body (str "(defn " form " [] " value ")")}))

(defn- two-ops [file]
  (patch/concat-patch (replace-op file "alpha" 10) (replace-op file "beta" 20)))

(def ^:private applied-src
  "(ns rtx.fixture)\n\n(defn alpha [] 10)\n\n(defn beta [] 20)\n")

(defn- full-census
  "Edge census that reports a baseline for every anchor, so no rescan runs."
  [anchors _]
  {:anchors anchors :resolved anchors :outgoing (zipmap anchors (repeat 1))})

(defn- clean-restore
  "Index recovery port that certifies every restored file."
  [files _]
  {:snippets 1 :updated-files (count files) :certified-files (set files) :errors []})

(defmacro ^:private gated
  "Run body with the verification port bound to `verify-fn`, a full baseline
   census and a clean index-recovery port."
  [verify-fn & body]
  `(binding [baseline/*edge-census* full-census
             pa/*verify-index!*     ~verify-fn
             pa/*restore-index!*    clean-restore]
     ~@body))

;; =============================================================================
;; Success
;; =============================================================================

(deftest success-without-scope-applies-every-op-and-skips-the-gate
  (let [[dir file] (fixture!)]
    (try
      (let [res (pa/apply-patch! (two-ops file) {})
            ok  (:ok res)]
        (is (r/ok? res) (pr-str res))
        (is (= #{:ops-executed :files-changed :results :hunks} (set (keys ok))))
        (is (= 2 (:ops-executed ok)))
        (is (= [file] (:files-changed ok)))
        (is (= 2 (count (:results ok))))
        (is (= {file 1} (:hunks ok)) "adjacent edits merge into one hunk")
        (is (= applied-src (slurp file)))
        (testing "the result carries the pre-images and the post-images"
          (is (= {file src} (::pa/pre-images (meta res))))
          (is (= {(fg/canonical-path file) (fg/content-hash applied-src)}
                 (pa/post-images res)))))
      (finally (delete-tree! dir)))))

(deftest success-with-scope-runs-the-gate-and-marks-verified
  (let [[dir file] (fixture!)
        seen       (atom [])]
    (try
      (let [res (gated (fn [args] (swap! seen conj args) (r/ok {:isomorphic? true}))
                  (pa/apply-patch! (two-ops file) {:scope dir}))
            ok  (:ok res)]
        (is (r/ok? res) (pr-str res))
        (is (true? (:verified? ok)))
        (is (false? (:behavior-mode? ok)))
        (is (not (contains? ok :verify-skipped)))
        (is (= applied-src (slurp file)))
        (testing "verify sees scope, every changed file, and the patch's anchors"
          (is (= [{:scope         dir
                   :changed-files [file]
                   :anchor-qns    #{"rtx.fixture/alpha" "rtx.fixture/beta"}}]
                 @seen))))
      (finally (delete-tree! dir)))))

(deftest declared-allowances-are-forwarded-to-verify
  (let [[dir file] (fixture!)
        seen       (atom nil)
        edges      [{:from "rtx.fixture/alpha" :to "clojure.core/inc"}]]
    (try
      (gated (fn [args] (reset! seen args) (r/ok {:isomorphic? true}))
        (pa/apply-patch! (replace-op file "alpha" 10)
                         {:scope dir
                          :allowed-new-edges edges
                          :allowed-missing-requires [{:ns "rtx.fixture" :needs "x.y"}]
                          :allowed-orphaned-reexports ["rtx.fixture/alpha"]}))
      (is (= edges (:allowed-new-edges @seen)))
      (is (= [{:ns "rtx.fixture" :needs "x.y"}] (:allowed-missing-requires @seen)))
      (is (= ["rtx.fixture/alpha"] (:allowed-orphaned-reexports @seen)))
      (finally (delete-tree! dir)))))

(deftest an-off-scope-root-abstains-from-the-gate
  (let [scope (temp-dir!)
        [root file] (fixture!)
        called? (atom false)]
    (try
      (let [res (gated (fn [_] (reset! called? true) (r/ok {}))
                  (pa/apply-patch! (replace-op file "alpha" 10)
                                   {:scope scope :root root}))
            ok  (:ok res)]
        (is (r/ok? res) (pr-str res))
        (is (= :worktree-root (:verify-skipped ok)))
        (is (not (contains? ok :verified?)))
        (is (false? @called?) "the gate never ran"))
      (finally (delete-tree! scope) (delete-tree! root)))))

(deftest a-preview-executes-nothing
  (let [[dir file] (fixture!)]
    (try
      (let [res (pa/apply-patch! (two-ops file) {:preview? true})]
        (is (r/ok? res))
        (is (= #{:preview? :summary} (set (keys (:ok res)))))
        (is (true? (get-in res [:ok :preview?])))
        (is (= src (slurp file))))
      (finally (delete-tree! dir)))))

;; =============================================================================
;; Mid-transaction failure -> rollback
;; =============================================================================

(deftest a-failing-second-op-rolls-back-the-first
  (let [[dir file] (fixture!)
        bad        (replace-op file "missing" 0)]
    (try
      (let [res (pa/apply-patch! (patch/concat-patch (replace-op file "alpha" 10) bad) {})]
        (is (= :rollback (:error res)) (pr-str res))
        (is (= #{:error :rollback-ok? :failed-op :reason :detail :ops-before-failure}
               (set (keys res))))
        (is (true? (:rollback-ok? res)))
        (is (= 1 (:ops-before-failure res)))
        (is (= bad (:failed-op res)))
        (is (keyword? (:reason res)))
        (is (map? (:detail res)))
        (is (not (contains? (:detail res) :error)))
        (is (= src (slurp file)) "the first op's write is undone"))
      (finally (delete-tree! dir)))))

(deftest a-cancelled-caller-stops-at-the-first-op-boundary
  (let [[dir file] (fixture!)]
    (try
      (let [res (binding [admission/*cancel-token* (doto (admission/new-token)
                                                     (admission/cancel!))]
                  (pa/apply-patch! (two-ops file) {}))]
        (is (= :rollback (:error res)))
        (is (= :carto/cancelled (:reason res)))
        (is (= 0 (:ops-before-failure res)))
        (is (= #{:message} (set (keys (:detail res)))))
        (is (re-find #"before op 1 of 2" (get-in res [:detail :message])))
        (is (true? (:rollback-ok? res)))
        (is (= src (slurp file))))
      (finally (delete-tree! dir)))))

;; =============================================================================
;; Verify failure -> rollback
;; =============================================================================

(deftest a-verify-fault-rolls-back-with-the-fault-as-detail
  (let [[dir file] (fixture!)
        fault      (r/err :iso/not-isomorphic {:new-edges [["a" "b"]]})]
    (try
      (let [res (gated (fn [_] fault)
                  (pa/apply-patch! (two-ops file) {:scope dir}))]
        (is (= {:error :verify-failed :rollback-ok? true :detail fault} res))
        (is (= src (slurp file))))
      (finally (delete-tree! dir)))))

(deftest a-throwing-verify-rolls-back-as-verify-failed
  (let [[dir file] (fixture!)]
    (try
      (let [res (gated (fn [_] (throw (ex-info "verify exploded" {})))
                  (pa/apply-patch! (two-ops file) {:scope dir}))]
        (is (= :verify-failed (:error res)))
        (is (true? (:rollback-ok? res)))
        (is (= {:error :verify-failed
                :message "verify exploded"
                :class "class clojure.lang.ExceptionInfo"}
               (:detail res)))
        (is (= src (slurp file))))
      (finally (delete-tree! dir)))))

(deftest an-exhausted-verify-budget-is-inconclusive
  (let [[dir file] (fixture!)
        budget     (r/err :iso/budget-exhausted {:isomorphic? :unknown})]
    (try
      (let [res (gated (fn [_] budget)
                  (pa/apply-patch! (two-ops file) {:scope dir}))]
        (is (= {:error :verify-inconclusive :rollback-ok? true :detail budget} res))
        (is (= src (slurp file))))
      (finally (delete-tree! dir)))))

(deftest a-failed-index-recovery-marks-the-rollback-incomplete
  (let [[dir file] (fixture!)
        fault      (r/err :iso/not-isomorphic {})]
    (try
      (let [res (binding [baseline/*edge-census* full-census
                          pa/*verify-index!*     (fn [_] fault)
                          pa/*restore-index!*    (fn [_ _] {:errors ["offline"]})]
                  (pa/apply-patch! (two-ops file) {:scope dir}))]
        (is (= :verify-failed (:error res)))
        (is (false? (:rollback-ok? res)))
        (is (false? (get-in res [:index-recovery :ok?])))
        (is (= src (slurp file)) "the files are restored regardless"))
      (finally (delete-tree! dir)))))

;; =============================================================================
;; Conflict / refusal
;; =============================================================================

(deftest a-stale-expected-hash-is-refused-before-any-write
  (let [[dir file] (fixture!)
        stale      (fg/content-hash "(ns rtx.fixture)\n")]
    (try
      (let [res (pa/apply-patch! (two-ops file) {:expected-hashes {file stale}})]
        (is (= #{:error :file :conflicts :message} (set (keys res))))
        (is (= :patch/conflict (:error res)))
        (is (= file (:file res)))
        (is (= [{:file file :expected-hash stale :actual-hash (fg/content-hash src)}]
               (:conflicts res)))
        (is (re-find #"changed since the edit was planned" (:message res)))
        (is (= src (slurp file))))
      (finally (delete-tree! dir)))))

(deftest a-held-file-lock-refuses-the-transaction
  (let [[dir file] (fixture!)
        held       (CountDownLatch. 1)
        release    (CountDownLatch. 1)
        holder     (future (fg/with-file-locks [file]
                             (.countDown held)
                             (.await release 10 TimeUnit/SECONDS)))]
    (try
      (.await held 10 TimeUnit/SECONDS)
      (let [res (binding [fg/*lock-timeout-ms* 200]
                  (pa/apply-patch! (two-ops file) {}))]
        (is (= :carto/file-locked (:error res)) (pr-str res))
        (is (string? (:message res)))
        (is (= src (slurp file))))
      (finally
        (.countDown release)
        (deref holder 10000 nil)
        (delete-tree! dir)))))
