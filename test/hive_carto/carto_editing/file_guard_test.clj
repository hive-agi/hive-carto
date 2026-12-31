;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.file-guard-test
  "Striped file locks, atomic replacement and the write journal."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.file-guard :as fg]
            [clojure.string :as str]
            [hive-carto.carto-editing.stripe-lock :as sl])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.util.concurrent CountDownLatch TimeUnit]))

(defn- temp-dir!
  []
  (let [d (.toFile (Files/createTempDirectory "file-guard-" (make-array FileAttribute 0)))]
    (.deleteOnExit d)
    d))

(defn- temp-file!
  [dir name content]
  (let [f (java.io.File. ^java.io.File dir ^String name)]
    (spit f content)
    (.deleteOnExit f)
    (.getCanonicalPath f)))

(defn- siblings
  [dir]
  (set (.list ^java.io.File dir)))

(deftest atomic-write-replaces-content-and-leaves-no-temp-file
  (let [dir  (temp-dir!)
        path (temp-file! dir "a.clj" "old")
        j    (fg/new-journal)]
    (Files/setPosixFilePermissions (.toPath (java.io.File. path))
                                   (PosixFilePermissions/fromString "rwxr-x---"))
    (binding [fg/*journal* j]
      (fg/atomic-write! path "new content"))
    (is (= "new content" (slurp path)))
    (is (= #{"a.clj"} (siblings dir)) "the temp sibling is gone")
    (is (= "rwxr-x---" (PosixFilePermissions/toString
                        (Files/getPosixFilePermissions
                         (.toPath (java.io.File. path))
                         (make-array java.nio.file.LinkOption 0))))
        "the replacement keeps the original permissions")
    (is (= {path (fg/content-hash "new content")} @j)
        "the post-image is journaled under the canonical path")))

(deftest a-write-that-throws-mid-way-leaves-the-target-whole
  (let [dir  (temp-dir!)
        path (temp-file! dir "b.clj" "(ns complete)\n")]
    (with-redefs-fn {#'fg/write-temp!
                     (fn [tmp ^String content]
                       (spit (.toFile ^java.nio.file.Path tmp) (subs content 0 3))
                       (throw (ex-info "disk full" {})))}
      (fn []
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"disk full"
                              (fg/atomic-write! path "(ns partially-written)\n")))))
    (is (= "(ns complete)\n" (slurp path)) "the target still holds its old bytes")
    (is (= #{"b.clj"} (siblings dir)) "the partial temp file was removed")))

(deftest delete-file-journals-a-nil-post-image
  (let [dir  (temp-dir!)
        path (temp-file! dir "c.clj" "x")
        j    (fg/new-journal)]
    (binding [fg/*journal* j]
      (is (true? (fg/delete-file! path))))
    (is (not (.exists (java.io.File. path))))
    (is (= {path nil} @j))))

(deftest lock-plan-orders-by-stripe-and-dedupes
  (let [dir   (temp-dir!)
        a     (temp-file! dir "a.clj" "")
        b     (temp-file! dir "b.clj" "")
        plan  (fg/lock-plan [b a b nil ""])]
    (is (= (sort (map :stripe plan)) (map :stripe plan)))
    (is (= #{a b} (set (mapcat :files plan))))
    (is (= plan (fg/lock-plan [a b])) "argument order does not change the plan")))

(deftest a-held-lock-times-out-loudly-naming-the-file
  (let [dir      (temp-dir!)
        path     (temp-file! dir "held.clj" "")
        acquired (CountDownLatch. 1)
        release  (CountDownLatch. 1)
        holder   (future
                   (fg/with-file-locks [path]
                     (.countDown acquired)
                     (.await release 10 TimeUnit/SECONDS)))]
    (try
      (is (.await acquired 10 TimeUnit/SECONDS))
      (let [e (binding [fg/*lock-timeout-ms* 100]
                (try (fg/with-file-locks [path] :entered)
                     (catch clojure.lang.ExceptionInfo e e)))]
        (is (fg/locked-error? e))
        (is (= path (:file (ex-data e))))
        (is (str/includes? (ex-message e) (str path " is locked (stripe "))))
      (finally
        (.countDown release)
        (deref holder 10000 nil)))
    (is (= :entered (fg/with-file-locks [path] :entered))
        "the lock is free again once the holder finishes")))

(deftest locks-are-reentrant-on-one-thread
  (let [dir  (temp-dir!)
        path (temp-file! dir "r.clj" "")]
    (is (= :inner (fg/with-file-locks [path]
                    (fg/with-file-locks [path] :inner))))))

(deftest opposite-acquisition-orders-never-deadlock
  (let [dir    (temp-dir!)
        a      (temp-file! dir "a.clj" "")
        b      (temp-file! dir "b.clj" "")
        errors (atom 0)
        start  (CountDownLatch. 1)
        worker (fn [paths]
                 (future
                   (.await start)
                   (dotimes [_ 300]
                     (try
                       (binding [fg/*lock-timeout-ms* 2000]
                         (fg/with-file-locks paths
                           (Thread/yield)))
                       (catch clojure.lang.ExceptionInfo _
                         (swap! errors inc))))
                   :done))
        t1     (worker [a b])
        t2     (worker [b a])]
    (.countDown start)
    (testing "both workers finish and no acquire ever timed out"
      (is (= :done (deref t1 30000 :hung)))
      (is (= :done (deref t2 30000 :hung)))
      (is (zero? @errors)))))

;; =============================================================================
;; Guarded single-file edits ([CARTO-SCALE-T4c])
;; =============================================================================

(deftest guarded-write-refuses-a-stale-pre-image
  (let [dir  (temp-dir!)
        path (temp-file! dir "e.edn" "{:a 1}")
        seen (fg/content-hash "{:a 1}")]
    (spit path "{:a 2}")
    (let [e (try (fg/guarded-write! path "{:a 1 :b 1}" seen) nil
                 (catch clojure.lang.ExceptionInfo e e))]
      (is (= :carto/write-conflict (:error (ex-data e))))
      (is (fg/conflict-error? e)))
    (is (= "{:a 2}" (slurp path)) "the other edit survives")
    (testing "the current pre-image, or none, writes"
      (fg/guarded-write! path "{:a 3}" (fg/content-hash "{:a 2}"))
      (is (= "{:a 3}" (slurp path)))
      (fg/guarded-write! path "{:a 4}")
      (is (= "{:a 4}" (slurp path))))))

(deftest update-file-never-loses-a-concurrent-update
  (let [dir     (temp-dir!)
        path    (temp-file! dir "counter.txt" "0")
        n       16
        start   (CountDownLatch. 1)
        workers (doall (for [_ (range n)]
                         (future
                           (.await start)
                           (dotimes [_ 25]
                             (fg/update-file! path #(str (inc (parse-long %))))))))]
    (.countDown start)
    (run! deref workers)
    (is (= (str (* n 25)) (slurp path))
        "read-transform-write under the lock: every increment lands")))

(deftest update-file-reports-what-it-did
  (let [dir  (temp-dir!)
        path (temp-file! dir "u.txt" "x")]
    (is (= {:old "x" :new "x" :written? false} (fg/update-file! path (constantly nil))))
    (is (= {:old "x" :new "y" :written? true} (fg/update-file! path (constantly "y"))))
    (let [absent (.getCanonicalPath (java.io.File. ^java.io.File dir "new.txt"))]
      (is (= {:old nil :new "z" :written? true} (fg/update-file! absent (fn [old] (when (nil? old) "z")))))
      (is (= "z" (slurp absent))))))

(deftest restore-if-unchanged-leaves-a-later-edit-alone
  (let [dir  (temp-dir!)
        path (temp-file! dir "r.clj" "mine")]
    (testing "the file still holds what we wrote: restored"
      (is (= :restored (fg/restore-if-unchanged! path "before" (fg/content-hash "mine"))))
      (is (= "before" (slurp path))))
    (testing "someone edited it since: left alone"
      (spit path "theirs")
      (is (= :conflict (fg/restore-if-unchanged! path "before" (fg/content-hash "mine"))))
      (is (= "theirs" (slurp path))))
    (testing "a file we created is removed on restore to absent"
      (let [created (temp-file! dir "c.clj" "new")]
        (is (= :restored (fg/restore-if-unchanged! created nil (fg/content-hash "new"))))
        (is (not (.exists (java.io.File. ^String created))))))))

;; =============================================================================
;; Holder records, stale-holder reclaim and fencing
;; =============================================================================

(defn- stubborn-holder!
  "Start a thread that takes `path`'s lock under `ctx` and then blocks,
   ignoring interrupts, until `release` counts down; afterwards it tries one
   guarded write and delivers the outcome to `outcome`. -> the Thread."
  [path ctx ^CountDownLatch acquired ^CountDownLatch release outcome]
  (doto (Thread.
         (fn []
           (try
             (binding [sl/*holder-context* ctx]
               (fg/with-file-locks [path]
                 (.countDown acquired)
                 (loop []
                   (when-not (try (.await release 10 TimeUnit/SECONDS)
                                  (catch InterruptedException _interrupt-ignored-by-design
                                    false))
                     (recur)))
                 (fg/atomic-write! path "late write")
                 (deliver outcome :wrote)))
             (catch clojure.lang.ExceptionInfo e
               (deliver outcome (:error (ex-data e))))
             (catch Throwable t
               (deliver outcome t)))))
    (.setDaemon true)
    (.start)))

(deftest a-dead-holder-thread-is-reclaimed-on-contention
  (let [dir    (temp-dir!)
        path   (temp-file! dir "dead.clj" "orig")
        stripe (fg/stripe-index path)
        t      (Thread. (fn [] (#'sl/acquire-stripe! stripe [path] 1000)))]
    (.start t)
    (.join t 5000)
    (is (not (.isAlive t)) "the holder died without releasing")
    (is (= :dead (:liveness (first (filter #(= stripe (:stripe %)) (sl/held-stripes))))))
    (is (= :entered (binding [fg/*lock-timeout-ms* 2000]
                      (fg/with-file-locks [path] :entered)))
        "a waiter reclaims a stripe whose holder thread is dead")
    (is (not-any? #(= stripe (:stripe %)) (sl/held-stripes)))))

(deftest an-abandoned-holder-is-reclaimed-after-grace-and-fenced
  (let [dir       (temp-dir!)
        path      (temp-file! dir "abandoned.clj" "orig")
        given-up  (atom false)
        acquired  (CountDownLatch. 1)
        release   (CountDownLatch. 1)
        outcome   (promise)
        holder    (stubborn-holder! path {:op "extract-namespace"
                                          :abandoned? (fn [] @given-up)}
                                    acquired release outcome)]
    (try
      (is (.await acquired 5 TimeUnit/SECONDS))
      (testing "a live holder whose caller still waits is not reclaimed"
        (let [e (binding [fg/*lock-timeout-ms* 300 sl/*abandoned-grace-ms* 50]
                  (try (fg/with-file-locks [path] :entered)
                       (catch clojure.lang.ExceptionInfo e e)))]
          (is (fg/locked-error? e))))
      (reset! given-up true)
      (testing "once its caller gives up, a waiter reclaims it after the grace"
        (is (= :entered (binding [fg/*lock-timeout-ms* 3000 sl/*abandoned-grace-ms* 200]
                          (fg/with-file-locks [path]
                            (fg/atomic-write! path "waiter write")
                            :entered)))))
      (testing "the reclaimed holder's late write is refused and its release frees nothing"
        (let [entered  (CountDownLatch. 1)
              leave    (CountDownLatch. 1)
              newcomer (future (fg/with-file-locks [path]
                                 (.countDown entered)
                                 (.await leave 10 TimeUnit/SECONDS)
                                 :newcomer))]
          (is (.await entered 5 TimeUnit/SECONDS))
          (.countDown release)
          (is (= :carto/lock-revoked (deref outcome 5000 :hung)))
          (.join ^Thread holder 5000)
          (is (fg/locked-error?
               (binding [fg/*lock-timeout-ms* 200]
                 (try (fg/with-file-locks [path] :entered)
                      (catch clojure.lang.ExceptionInfo e e))))
              "the newcomer still holds the stripe after the old holder unwound")
          (.countDown leave)
          (is (= :newcomer (deref newcomer 5000 :hung)))))
      (is (= "waiter write" (slurp path)))
      (finally
        (.countDown release)))))

(deftest a-locked-error-names-holder-stripe-and-reclaim
  (let [dir      (temp-dir!)
        path     (temp-file! dir "named.clj" "")
        acquired (CountDownLatch. 1)
        release  (CountDownLatch. 1)
        outcome  (promise)
        stripe   (fg/stripe-index path)]
    (stubborn-holder! path {:op "extract-namespace" :abandoned? (constantly false)}
                      acquired release outcome)
    (try
      (is (.await acquired 5 TimeUnit/SECONDS))
      (let [e    (binding [fg/*lock-timeout-ms* 100]
                   (try (fg/with-file-locks [path] :entered)
                        (catch clojure.lang.ExceptionInfo e e)))
            data (ex-data e)
            msg  (ex-message e)]
        (is (= stripe (:stripe data)))
        (is (= "extract-namespace" (get-in data [:holder :op])))
        (is (= :live (get-in data [:holder :liveness])))
        (is (string? (get-in data [:holder :holder-id])))
        (is (str/includes? msg (str "stripe " stripe)))
        (is (str/includes? msg "extract-namespace"))
        (is (str/includes? msg (get-in data [:holder :holder-id])))
        (is (str/includes? msg "guard-release")))
      (testing "guard release refuses a live holder unless forced"
        (is (= :live-holder (:reason (sl/reclaim-stripe! stripe false))))
        (is (true? (:released? (sl/reclaim-stripe! stripe true))))
        (is (= :entered (fg/with-file-locks [path] :entered))))
      (finally
        (.countDown release)
        (deref outcome 5000 nil)))))
