(ns hive-carto.cartography.nested-timeout-lock-test
  "A call that times out marks its own file locks abandoned even when it runs
   nested inside another call (tool an earlier bug report).

   A nested call used to share its parent's cancel token, and only a call
   that owned its token cancelled it on timeout. A nested call that timed out
   therefore left its stripes with a holder that read :live for as long as
   the parent ran, so no waiter reclaimed them and every writer to that path
   failed carto/file-locked."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.stripe-lock :as sl])
  (:import [java.util.concurrent CountDownLatch TimeUnit]))

(def ^:private invoke-with-timeout @#'tools/invoke-with-timeout)

(deftest call-tokens-chain-to-the-enclosing-calls
  (testing "a top-level call owns a fresh token and has no outer tokens"
    (let [{:keys [token outer]} (admission/call-tokens)]
      (is (some? token))
      (is (= [] outer))))
  (testing "a nested call owns a fresh token and carries its parents' tokens"
    (let [parent (admission/new-token)
          grand  (admission/new-token)
          {:keys [token outer]} (binding [admission/*cancel-token*        parent
                                          admission/*outer-cancel-tokens* [grand]]
                                  (admission/call-tokens))]
      (is (not (identical? token parent)))
      (is (= [grand parent] outer))
      (is (not (admission/token-cancelled? token outer)))
      (admission/cancel! token)
      (is (admission/token-cancelled? token outer) "its own cancel")
      (is (not (.get ^java.util.concurrent.atomic.AtomicBoolean parent))
          "cancelling the nested call leaves the parent running")))
  (testing "a cancelled ancestor cancels the current call"
    (let [grand (doto (admission/new-token) (admission/cancel!))]
      (binding [admission/*cancel-token*        (admission/new-token)
                admission/*outer-cancel-tokens* [grand]]
        (is (admission/cancelled?))
        (is (thrown? clojure.lang.ExceptionInfo (admission/check-cancelled!)))))))

(deftest a-nested-timed-out-call-leaves-no-file-lock-stuck
  (let [f        (doto (java.io.File/createTempFile "nested-timeout-" ".clj") (.deleteOnExit))
        path     (.getCanonicalPath f)
        stripe   (fg/stripe-index path)
        acquired (CountDownLatch. 1)
        release  (CountDownLatch. 1)
        late     (promise)
        handler  (fn [_]
                   (try
                     (fg/with-file-locks [path]
                       (.countDown acquired)
                       (loop []
                         (when-not (try (.await release 10 TimeUnit/SECONDS)
                                        (catch InterruptedException _interrupt-ignored-by-design
                                          false))
                           (recur)))
                       (fg/atomic-write! path "late write")
                       (deliver late :wrote))
                     (catch clojure.lang.ExceptionInfo e
                       (deliver late (:error (ex-data e))))))
        parent   (admission/new-token)]
    (try
      ;; The enclosing call is still running: its token is bound and never set.
      (let [out (binding [admission/*cancel-token* parent]
                  (invoke-with-timeout "nested-probe" handler {} 300))]
        (is (str/includes? (:text out) "nested-probe timed out")))
      (is (.await acquired 5 TimeUnit/SECONDS))
      (is (not (.get ^java.util.concurrent.atomic.AtomicBoolean parent))
          "the parent was not cancelled by its child's timeout")
      (testing "the nested holder reads as abandoned and is named"
        (let [held (first (filter #(= stripe (:stripe %)) (sl/held-stripes)))]
          (is (= :abandoned (:liveness held)))
          (is (str/starts-with? (str (:op held)) "nested-probe"))))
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
