;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.tools-timeout-test
  "Tests for the carto dispatch timeout boundary — resolve-timeout-ms +
   invoke-with-timeout. A runaway or blocked carto handler must fail LOUD,
   never hang the caller.

   Pedro directive 2026-07-09: 'add a timeout option for carto calls; shouldn't
   hang forever anyway' (carto structural-search hung 3m+).

   Hermetic: exercises only the pure/bounded dispatch helpers with synthetic
   handlers — no carto store, no nREPL, no hive-mcp."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.carto-editing.edit-progress :as progress]
            [clojure.data.json :as json]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.stripe-lock :as sl]))

(def ^:private resolve-timeout-ms @#'tools/resolve-timeout-ms)
(def ^:private invoke-with-timeout @#'tools/invoke-with-timeout)

(deftest resolve-timeout-ms-priority
  (testing "default budget when nothing supplied"
    (is (= 120000 (resolve-timeout-ms {}))))
  (testing ":timeout is SECONDS -> ms"
    (is (= 5000 (resolve-timeout-ms {:timeout 5}))))
  (testing ":timeout-ms is MILLISECONDS"
    (is (= 250 (resolve-timeout-ms {:timeout-ms 250}))))
  (testing ":timeout-ms takes precedence over :timeout"
    (is (= 250 (resolve-timeout-ms {:timeout-ms 250 :timeout 5}))))
  (testing "non-positive disables the bound (nil = unbounded/opt-out)"
    (is (nil? (resolve-timeout-ms {:timeout 0})))
    (is (nil? (resolve-timeout-ms {:timeout-ms -1})))))

(deftest invoke-fast-passes-through
  (testing "a handler that returns within budget yields its result verbatim"
    (is (= {:ok :fast}
           (invoke-with-timeout "probe" (fn [_] {:ok :fast}) {} 1000)))))

(deftest invoke-timeout-is-loud-and-prompt
  (testing "a handler that overruns the budget returns a loud error-result, not a hang"
    (let [t0  (System/currentTimeMillis)
          out (invoke-with-timeout "slowcmd" (fn [_] (Thread/sleep 4000) :never) {} 150)
          dt  (- (System/currentTimeMillis) t0)]
      (is (map? out))
      (is (= "text" (:type out)))
      (is (str/includes? (:text out) "slowcmd timed out"))
      (testing "returns well before the handler would have finished (~150ms, not 4s)"
        (is (< dt 2000))))))

(deftest invoke-unbounded-runs-directly
  (testing "nil timeout-ms bypasses the future wrapper (opt-out path)"
    (is (= {:ok :direct}
           (invoke-with-timeout "probe" (fn [_] {:ok :direct}) {} nil)))))

(deftest invoke-handler-exception-is-loud
  (testing "a throwing handler under a budget becomes a loud error-result"
    (let [out (invoke-with-timeout "boom" (fn [_] (throw (ex-info "kaboom" {}))) {} 1000)]
      (is (= "text" (:type out)))
      (is (str/includes? (:text out) "boom failed")))))

(deftest a-timed-out-call-leaves-no-file-lock-stuck
  (let [f        (doto (java.io.File/createTempFile "guard-timeout-" ".clj") (.deleteOnExit))
        path     (.getCanonicalPath f)
        stripe   (fg/stripe-index path)
        acquired (java.util.concurrent.CountDownLatch. 1)
        release  (java.util.concurrent.CountDownLatch. 1)
        late     (promise)
        handler  (fn [_]
                   (try
                     (fg/with-file-locks [path]
                       (.countDown acquired)
                       (loop []
                         (when-not (try (.await release 10 java.util.concurrent.TimeUnit/SECONDS)
                                        (catch InterruptedException _interrupt-ignored-by-design
                                          false))
                           (recur)))
                       (fg/atomic-write! path "late write")
                       (deliver late :wrote))
                     (catch clojure.lang.ExceptionInfo e
                       (deliver late (:error (ex-data e))))))]
    (try
      (let [out (invoke-with-timeout "guard-probe" handler {} 300)]
        (is (str/includes? (:text out) "guard-probe timed out")))
      (is (.await acquired 5 java.util.concurrent.TimeUnit/SECONDS))
      (testing "the stuck holder is named and reads as abandoned once its caller gave up"
        (let [held (first (filter #(= stripe (:stripe %)) (sl/held-stripes)))]
          (is (= :abandoned (:liveness held)))
          (is (str/starts-with? (str (:op held)) "guard-probe"))))
      (testing "the next writer reclaims the stripe instead of failing file-locked"
        (is (= :entered (binding [fg/*lock-timeout-ms* 3000 sl/*abandoned-grace-ms* 100]
                          (fg/with-file-locks [path]
                            (fg/atomic-write! path "next writer")
                            :entered)))))
      (.countDown release)
      (is (= :carto/lock-revoked (deref late 5000 :hung))
          "the abandoned handler's late write is refused")
      (is (= "next writer" (slurp path)))
      (finally
        (.countDown release)))))

(deftest raw-splice-call-timeout-never-erases-a-landed-write
  (let [landed (promise)
        wait (promise)
        out (invoke-with-timeout
             "raw-splice"
             (fn [_]
               (reset! progress/*receipt* {:command "raw-splice" :applied? true
                                           :journaled? true :file "/tmp/f"})
               (deliver landed true)
               @wait)
             {} 120)]
    (try
      (is (= true (deref landed 1000 false)))
      (is (str/includes? (:text out) "\"applied?\":true"))
      (is (str/includes? (:text out) "\"reindexed?\":false"))
      (is (str/includes? (:text out) "\"reindex-pending\":true"))
      (finally (deliver wait true)))))

(deftest raw-splice-call-timeout-before-write-is-not-falsely-negative
  (let [wait (promise)
        out (invoke-with-timeout "raw-splice" (fn [_] @wait) {} 80)]
    (try
      (is (str/includes? (:text out) "\"applied?\":null"))
      (is (str/includes? (:text out) "\"write-outcome\":\"unknown\""))
      (is (str/includes? (:text out) "no write receipt yet"))
      (finally (deliver wait true)))))

(defn- timed-out-with-receipt
  "The answer of a raw-splice call that timed out after its handler published
   RECEIPT, decoded. The handler publishes before it blocks, so the deadline
   always finds the receipt."
  [receipt]
  (let [published (promise)
        wait      (promise)
        out       (invoke-with-timeout "raw-splice"
                                       (fn [_]
                                         (reset! progress/*receipt* receipt)
                                         (deliver published true)
                                         @wait)
                                       {} 300)]
    (try
      (is (true? (deref published 1000 false)))
      (json/read-str (:text out) :key-fn keyword)
      (finally (deliver wait true)))))

(deftest raw-splice-timeout-after-an-unjournaled-landing-is-not-ok
  ;; Review round 2, finding 2: a receipt that landed with no journal used to
  ;; default to ok? true and :write-outcome :applied at the deadline.
  (let [answer (timed-out-with-receipt
                {:command "raw-splice" :ok? false :applied? true :journaled? false
                 :file "/tmp/f" :error "Raw splice could not be journaled and rollback failed"})]
    (is (false? (:ok? answer)))
    (is (true? (:applied? answer)))
    (is (= "applied-unjournaled" (:write-outcome answer)))
    (is (str/includes? (:next answer) "check /tmp/f before retrying"))))

(deftest raw-splice-timeout-answer-names-the-sync-and-keeps-the-index-outcome-internal
  (let [answer (timed-out-with-receipt
                {:command "raw-splice" :applied? true :journaled? true :commit-id "c1"
                 :file "/tmp/f" :scope "acme"
                 :index-outcome {:reindex :error :reason "offline"}})]
    (is (true? (:ok? answer)))
    (is (= "offline" (:reindex-error answer)))
    (is (str/includes? (:next answer) "carto sync scope=acme paths=[/tmp/f]"))
    (is (not (contains? answer :index-outcome)))))
