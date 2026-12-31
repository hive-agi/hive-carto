;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store-disk-test
  "Disk bounds of the action-log store (incident 20261125132658-7db58723),
   on FILE stores in their own temp dirs: the GC policy, the size cap that
   forces a keep-days-0 pass, the hard cap that stops persisting commits
   nothing could undo, snapshot bodies as gzip files (with inline legacy
   rows still readable), one transaction per commit, and undo/redo on top."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [datahike.api :as d]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.store.blob-files :as blob-files]
            [hive-carto.artisan.action-algebra.store.blobs :as blobs]
            [hive-carto.artisan.action-algebra.undo :as undo]
            [hive-carto.carto-editing.patch :as patch]))

(defn- temp-dir! []
  (.toFile (java.nio.file.Files/createTempDirectory
            "carto-action-log-disk" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(use-fixtures :each
  (fn [t]
    (store/reset-for-test!)
    (store/set-gc-policy! {})
    (try (t)
         (finally
           (store/await-storage-gc 10000)
           (store/reset-for-test!)
           (store/set-gc-policy! {})))))

(defn- with-file-store
  "Open a fresh file store with NO watcher (the open runs with a disabled
   policy), then put gc `policy` in force, call `(f path)`. Ticks are driven
   by the test with explicit times."
  [policy f]
  (let [dir  (temp-dir!)
        path (.getPath (io/file dir "action-log" "datahike"))]
    (try
      (store/set-gc-policy! {:enabled? false :delay-ms 0})
      (store/set-db-path! path)
      (store/ensure-conn!)
      (store/set-gc-policy! (merge {:enabled? false :delay-ms 0} policy))
      (f (store/current-db-path))
      (finally
        (store/reset-for-test!)
        (delete-tree! dir)))))

(def ^:private body (apply str (repeat 200 "(defn f [x] (inc x))\n")))

(defn- tx-count
  "The store's newest transaction id: it moves by one per transaction."
  []
  (:max-tx (store/db-snapshot)))

(deftest the-default-policy-collects-every-two-hours-keeping-no-days
  (let [p (store/resolve-gc-policy)]
    (is (:enabled? p))
    (is (zero? (:keep-days p)) "nothing reads old commit snapshots")
    (is (= (* 60 60 1000) (:min-age-ms p)) "the floor that makes a live sweep safe")
    (is (<= (* 60 60 1000) (:interval-ms p) (* 2 60 60 1000)))
    (is (= (* 10 1000 1000 1000) (:cap-bytes p)))
    (is (< (:cap-bytes p) (:hard-cap-bytes p)))
    (testing "overrides win and are validated by the schema"
      (store/set-gc-policy! {:interval-ms 3600000 :cap-bytes 5})
      (is (= [3600000 5] ((juxt :interval-ms :cap-bytes) (store/resolve-gc-policy)))))))

(deftest a-store-over-its-cap-forces-a-keep-days-0-pass
  (let [calls (atom [])]
    (with-file-store {:enabled? true :keep-days 7 :cap-bytes 1 :hard-cap-bytes Long/MAX_VALUE
                      :gc-fn (fn [_ cutoff opts] (swap! calls conj [cutoff opts]) #{})}
      (fn [path]
        (spit (store/gc-stamp-file path) (str (System/currentTimeMillis)))
        (let [r (store/run-gc-tick! @@#'store/conn-atom path (store/resolve-gc-policy)
                                    (System/currentTimeMillis))]
          (is (= :cap (:trigger r)) "the cap fires although the stamp is fresh")
          (is (zero? (:keep-days r)) "the forced pass keeps no days, whatever the policy says")
          (is (= 1 (count @calls)))
          (is (< (- (System/currentTimeMillis) (.getTime ^java.util.Date (ffirst @calls))) 60000)
              "remove-before is now, not 7 days ago")
          (is (= {:min-age-ms (* 60 60 1000)} (second (first @calls))) "the floor still holds"))))))

(deftest a-store-under-its-cap-collects-only-when-due
  (let [calls (atom 0)]
    (with-file-store {:enabled? true :gc-fn (fn [_ _ _] (swap! calls inc) #{})}
      (fn [path]
        (let [now  (System/currentTimeMillis)
              tick #(store/run-gc-tick! @@#'store/conn-atom path (store/resolve-gc-policy) %)]
          (spit (store/gc-stamp-file path) (str now))
          (is (= :not-due (:reason (tick now))))
          (is (zero? @calls))
          (is (= :interval (:trigger (tick (+ now (* 3 60 60 1000))))))
          (is (= 1 @calls))
          (is (not (store/degraded?))))))))

(deftest above-the-hard-cap-only-undoable-commits-are-persisted
  (with-file-store {:cap-bytes 1 :hard-cap-bytes 1}
    (fn [path]
      (is (:degraded? (store/check-store-size! path (store/resolve-gc-policy))))
      (is (store/degraded?))
      (let [bare (store/append-commit! (alog/make-commit {:id "bare" :timestamp (java.util.Date.)})
                                       {:advance-head [nil "bare"]})]
        (is (store/skipped? bare) "a commit with nothing to undo is skipped")
        (is (= {:error :action-log/skipped-hard-cap :skipped true} bare)
            "the skip names no commit id a caller could record")
        (is (nil? (store/load-commit "bare")))
        (is (nil? (store/head-commit)) "and HEAD does not move to it"))
      (store/append-commit! (alog/make-commit {:id "keep" :timestamp (java.util.Date.)
                                               :snapshot {"/a.clj" body}})
                            {:advance-head [nil "keep"]})
      (is (= "keep" (:commit/id (store/head-commit))) "an undoable commit is still persisted")
      (testing "back under the hard cap, everything is persisted again"
        (store/set-gc-policy! {:enabled? false :hard-cap-bytes Long/MAX_VALUE})
        (is (not (:degraded? (store/check-store-size! path (store/resolve-gc-policy)))))
        (store/append-commit! (alog/make-commit {:id "bare2" :parent-id "keep"
                                                 :timestamp (java.util.Date.)})
                              {:advance-head ["keep" "bare2"]})
        (is (some? (store/load-commit "bare2")))))))

(deftest snapshot-bodies-live-in-gzip-files-and-inline-rows-still-read
  (with-file-store {}
    (fn [path]
      (let [h (blobs/hash-content body)]
        (store/append-commit! (alog/make-commit {:id "f1" :timestamp (java.util.Date.)
                                                 :snapshot {"/a.clj" body}}))
        (testing "the body is a file beside the store, not a datom"
          (is (.exists (blob-files/blob-file (blob-files/blobs-root path) h)))
          (is (nil? (d/q '[:find ?c . :in $ ?h :where [?b :blob/hash ?h] [?b :blob/content ?c]]
                         (store/db-snapshot) h)))
          (is (= (count (.getBytes ^String body "UTF-8"))
                 (d/q '[:find ?n . :in $ ?h :where [?b :blob/hash ?h] [?b :blob/byte-count ?n]]
                      (store/db-snapshot) h))))
        (is (= {"/a.clj" body} (:commit/snapshot (store/load-commit "f1"))) "round-trip")
        (testing "a second commit with the same body writes no second file"
          (is (false? (blob-files/write-blob! (blob-files/blobs-root path) h body))))
        (testing "a legacy row whose body is an inline datom still loads"
          (let [old "(ns legacy)"
                oh  (blobs/hash-content old)]
            (store/transact! [{:blob/hash oh :blob/content old :blob/byte-count 11}
                              (store/commit->entity (alog/make-commit {:id "legacy"
                                                                       :timestamp (java.util.Date.)}))])
            (store/transact! [{:commit/id "legacy"
                               :commit/snapshot-edn (pr-str {"/l.clj" {:blob/hash oh}})}])
            (is (= {"/l.clj" old} (:commit/snapshot (store/load-commit "legacy"))))))))))

(deftest one-transaction-per-commit
  (with-file-store {}
    (fn [_]
      (let [t0 (tx-count)]
        (store/append-commit! (alog/make-commit {:id "a" :timestamp (java.util.Date.)
                                                 :snapshot {"/a.clj" body}})
                              {:advance-head [nil "a"]})
        (store/append-commit! (alog/make-commit {:id "b" :parent-id "a" :timestamp (java.util.Date.)
                                                 :snapshot {"/a.clj" (str body ";;")}})
                              {:advance-head ["a" "b"]})
        (is (= 2 (- (tx-count) t0)) "append + HEAD move are one transaction")
        (is (= "b" (:commit/id (store/head-commit))))
        (testing "the HEAD move is still a compare-and-swap"
          (is (thrown? Exception
                       (store/append-commit! (alog/make-commit {:id "c" :timestamp (java.util.Date.)})
                                             {:advance-head ["a" "c"]})))
          (is (nil? (store/load-commit "c")) "a failed CAS persists nothing of the commit")
          (is (= "b" (:commit/id (store/head-commit)))))))))

(defn- rf [qn file body] (patch/carto-patch :patch/replace-form {:qn qn :file file :new-body body}))

(deftest undo-and-redo-work-on-a-file-store
  (with-file-store {}
    (fn [path]
      (let [dir  (io/file (.getParentFile (io/file path)) "src")
            file (.getPath (io/file dir "foo.clj"))
            _    (.mkdirs dir)
            _    (spit file "(ns foo)\n\n(defn g [] 1)\n")
            before (slurp file)
            ctx  {:file-of {"foo/g" file}}
            t0   (tx-count)
            cres (commit/commit! {:patch (rf "foo/g" file "(defn g [] 2)")
                                  :inverse (rf "foo/g" file "(defn g [] 1)")
                                  :law {:ok? true}
                                  :action {:adt/type :Action :adt/variant :action/make-pure :qn "foo/g"}
                                  :conformal-delta {}}
                                 ctx)]
        (is (r/ok? cres))
        (is (= 1 (- (tx-count) t0)) "commit! writes one transaction")
        (is (str/includes? (slurp file) "2)"))
        (let [after (slurp file)
              t1    (tx-count)
              u     (undo/undo ctx)]
          (is (r/ok? u))
          (is (= before (slurp file)) "undo restores the bytes")
          (is (= 1 (- (tx-count) t1)) "undo flips reverted? and moves HEAD in one transaction")
          (is (true? (:commit/reverted? (store/load-commit (get-in cres [:ok :commit-id])))))
          (is (nil? (store/head-commit)))
          (let [rr (undo/redo ctx)]
            (is (r/ok? rr))
            (is (= after (slurp file)) "redo re-applies")
            (is (= (get-in cres [:ok :commit-id]) (:commit/id (store/head-commit))))
            (is (false? (:commit/reverted? (store/load-commit (get-in cres [:ok :commit-id])))))))
        (testing "the snapshot body came back from its gzip file"
          (is (= {file before} (select-keys (:commit/snapshot (store/load-commit (get-in cres [:ok :commit-id])))
                                            [file]))))))))

;; ---------------------------------------------------------------------------
;; The JVM-wide watcher, driven by an injected clock and sleep
;; ---------------------------------------------------------------------------

(defn- stepped-clock
  "A watcher seam whose sleep blocks until the test calls `step!`, and whose
   `sleeps` counts every sleep the watcher ENTERED: the first is the
   `:delay-ms` wait, each later one comes after a tick was recorded.
   -> {:seams {:now-ms :sleep!} :step! (fn []) :sleeps atom}"
  []
  (let [gate   (java.util.concurrent.Semaphore. 0)
        sleeps (atom 0)]
    {:seams  {:now-ms #(System/currentTimeMillis)
              :sleep! (fn [_ _] (swap! sleeps inc) (.acquire gate))}
     :step!  #(.release gate)
     :sleeps sleeps}))

(defn- wait-until
  "Poll `pred` every 10ms for at most `ms`. -> its last answer."
  [ms pred]
  (loop [left ms]
    (or (pred) (when (pos? left) (Thread/sleep 10) (recur (- left 10))))))

(defn- with-watched-store
  "Open a fresh file store with the watcher ENABLED on the stepped `clock`,
   gc `policy` over a one-day interval, call `(f path)`."
  [clock policy f]
  (let [dir  (temp-dir!)
        path (.getPath (io/file dir "action-log" "datahike"))]
    (try
      (store/set-gc-policy! (merge {:enabled? true :delay-ms 0 :check-interval-ms 1
                                    :interval-ms (* 24 60 60 1000) :timeout-ms 100}
                                   policy))
      (store/set-db-path! path)
      (binding [store/*watcher-clock* (:seams clock)]
        (store/ensure-conn!))
      (f (store/current-db-path))
      (finally
        (store/reset-for-test!)
        (delete-tree! dir)))))

(deftest a-reopen-mid-gc-keeps-one-live-watcher-that-ticks-the-new-store
  (let [clock   (stepped-clock)
        release (promise)
        calls   (atom 0)]
    (try
      (with-watched-store clock {:gc-fn (fn [_ _ _] (swap! calls inc) (future @release #{}))}
        (fn [_]
          ((:step! clock))                      ; past :delay-ms: first tick runs a GC
          (is (wait-until 5000 #(= 1 @calls)) "the first tick started a GC")
          (is (wait-until 5000 #(:in-flight? (#'store/gate-state))) "and it is still collecting")
          (let [thread (:thread @@#'store/watcher)]
            (store/reset-store!)                ; a reopen while that GC runs
            (is (store/watcher-alive?) "the JVM still has a watcher")
            (is (identical? thread (:thread @@#'store/watcher)) "exactly one: the same thread")
            (is (wait-until 5000 #(= 2 @(:sleeps clock))) "the first tick ended and the watcher parked")
            (is (:in-flight? (#'store/gate-state)) "its GC still collects")
            ((:step! clock))
            (is (wait-until 5000 #(= 3 @(:sleeps clock))) "the next tick ran and was recorded")
            (is (= :in-flight (:reason (store/last-tick))) "over the new conn, skipping the GC in flight"))))
      (finally (deliver release true)))))

(deftest a-timed-out-gc-still-running-is-not-started-again
  (let [release (promise)
        calls   (atom 0)]
    (try
      (with-file-store {:enabled? true :timeout-ms 50
                        :gc-fn (fn [_ _ _] (swap! calls inc) (future @release #{}))}
        (fn [path]
          (let [conn @@#'store/conn-atom
                p    (store/resolve-gc-policy)
                now  (System/currentTimeMillis)
                r1   (store/run-gc-tick! conn path p now)]
            (is (= :timeout (:status r1)) "the pass outlived its budget")
            (is (store/gc-in-flight?) "its future is still registered")
            (spit (store/gc-stamp-file path) "0")   ; due again, whatever the stamp
            (is (= :in-flight (:reason (store/run-gc-tick! conn path p (+ now 1000)))))
            (is (= 1 @calls) "no second GC beside the first")
            (deliver release true)
            (is (wait-until 5000 #(not (store/gc-in-flight?))))
            (is (= :interval (:trigger (store/run-gc-tick! conn path p (+ now 2000))))
                "once it is realized the next due tick collects")
            (is (= 2 @calls)))))
      (finally (deliver release true)))))

(deftest the-forced-gc-backoff-doubles-over-the-cap-and-resets-under-it
  (let [calls (atom 0)
        hour  (* 60 60 1000)]
    (with-file-store {:enabled? true :cap-bytes 1 :hard-cap-bytes Long/MAX_VALUE
                      :interval-ms (* 100 hour) :gc-fn (fn [_ _ _] (swap! calls inc) #{})}
      (fn [path]
        (spit (store/gc-stamp-file path) (str (System/currentTimeMillis)))
        (let [conn @@#'store/conn-atom
              tick #(store/run-gc-tick! conn path (store/resolve-gc-policy) %)
              t0   (System/currentTimeMillis)]
          (is (= {:ms (* 2 hour) :until (+ t0 (* 2 hour))} (:backoff (tick t0)))
              "a forced pass that left the store over its cap backs off 2h")
          (is (= :backoff (:reason (tick (+ t0 hour)))) "no forced pass inside it")
          (is (= {:ms (* 4 hour) :until (+ t0 (* 6 hour))} (:backoff (tick (+ t0 (* 2 hour)))))
              "the next forced miss doubles it")
          (is (= (* 8 hour) (:ms (:backoff (tick (+ t0 (* 6 hour)))))))
          (is (= 3 @calls) "one GC per expired backoff, not one per tick")
          (store/set-gc-policy! {:enabled? true :cap-bytes Long/MAX_VALUE :hard-cap-bytes Long/MAX_VALUE
                                 :interval-ms (* 100 hour) :gc-fn (fn [_ _ _] (swap! calls inc) #{})})
          (is (= :not-due (:reason (tick (+ t0 (* 7 hour))))))
          (is (nil? (:backoff @@#'store/gc-state)) "under the cap the backoff resets"))))))

(defn- old! [^java.io.File f] (.setLastModified f (- (System/currentTimeMillis) (* 2 60 60 1000))) f)

(deftest the-blob-sweep-removes-only-unreferenced-old-blobs
  (with-file-store {}
    (fn [path]
      (let [root  (blob-files/blobs-root path)
            live  (blobs/hash-content body)
            _     (store/append-commit! (alog/make-commit {:id "s1" :timestamp (java.util.Date.)
                                                           :snapshot {"/a.clj" body}}))
            dead  (blobs/hash-content "(ns dead)")
            young (blobs/hash-content "(ns young)")]
        (blob-files/write-blob! root dead "(ns dead)")
        (blob-files/write-blob! root young "(ns young)")
        (old! (blob-files/blob-file root live))
        (old! (blob-files/blob-file root dead))
        (is (= {:status :done :deleted 1}
               (store/sweep-blobs! @@#'store/conn-atom path (System/currentTimeMillis) (* 60 60 1000))))
        (is (not (.exists (blob-files/blob-file root dead))) "an old unreferenced blob is deleted")
        (is (.exists (blob-files/blob-file root live)) "a referenced blob is kept, however old")
        (is (.exists (blob-files/blob-file root young)) "a new unreferenced blob is kept (a write in flight)")
        (is (= {"/a.clj" body} (:commit/snapshot (store/load-commit "s1"))))))))

(deftest a-hard-cap-skip-leaves-head-and-undo-unchanged
  (with-file-store {}
    (fn [path]
      (let [dir  (io/file (.getParentFile (io/file path)) "src")
            file (.getPath (io/file dir "foo.clj"))
            _    (.mkdirs dir)
            _    (spit file "(ns foo)\n\n(defn g [] 1)\n")
            ctx  {:file-of {"foo/g" file}}
            plan (fn [n] {:patch (rf "foo/g" file (str "(defn g [] " n ")"))
                          :inverse (rf "foo/g" file "(defn g [] 1)")
                          :law {:ok? true}
                          :action {:adt/type :Action :adt/variant :action/make-pure :qn "foo/g"}
                          :conformal-delta {}})
            c1   (commit/commit! (plan 2) ctx)]
        (is (r/ok? c1))
        (store/set-gc-policy! {:enabled? false :hard-cap-bytes 1})
        (is (:degraded? (store/check-store-size! path (store/resolve-gc-policy))))
        (let [bare (store/append-commit! (alog/make-commit {:id "bare" :parent-id (get-in c1 [:ok :commit-id])
                                                            :timestamp (java.util.Date.)})
                                         {:advance-head [(get-in c1 [:ok :commit-id]) "bare"]})]
          (is (store/skipped? bare))
          (is (not (contains? bare :commit/id)) "the skip carries no commit id")
          (is (= (get-in c1 [:ok :commit-id]) (:commit/id (store/head-commit))) "HEAD did not move")
          (is (nil? (store/load-commit "bare")))
          (is (r/ok? (undo/undo ctx)) "undo reverts the stored commit, not the skipped one")
          (is (= "(ns foo)\n\n(defn g [] 1)\n" (slurp file))))
        (testing "the over-cap flag clears on the next check under the hard cap"
          (store/set-gc-policy! {:enabled? false :hard-cap-bytes Long/MAX_VALUE})
          (store/check-store-size! path (store/resolve-gc-policy))
          (is (not (store/degraded?))))))))

(deftest a-corrupt-blob-does-not-break-load-log
  (with-file-store {}
    (fn [path]
      (let [other "(ns other)"]
        (store/append-commit! (alog/make-commit {:id "k1" :timestamp #inst "2026-01-01" :snapshot {"/a.clj" body}}))
        (store/append-commit! (alog/make-commit {:id "k2" :timestamp #inst "2026-01-02" :snapshot {"/b.clj" other}}))
        (spit (blob-files/blob-file (blob-files/blobs-root path) (blobs/hash-content body)) "not gzip")
        (let [log (store/load-log)]
          (is (= ["k1" "k2"] (mapv :commit/id log)) "every commit still loads")
          (is (= {"/a.clj" {:blob/hash (blobs/hash-content body)}} (:commit/snapshot (first log)))
              "the corrupt entry is unavailable: its ref stays, no body")
          (is (= {"/b.clj" other} (:commit/snapshot (second log)))))))))

(deftest closing-the-store-stops-the-watcher
  (let [clock (stepped-clock)]
    (with-watched-store clock {:gc-fn (fn [_ _ _] #{})}
      (fn [_]
        (is (store/watcher-alive?))
        (store/close!)
        (is (not (store/watcher-alive?)) "close! stops the watcher")
        (is (nil? @@#'store/watcher))))))
