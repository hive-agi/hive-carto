;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.staleness.stat-cache-test
  "Card [CARTO-SCALE-T1a] 20260914120855-33ac6436: the per-read staleness
   marker must not re-hash a whole scope per call, and must stay exactly as
   true as the hashing probe it replaces.

   Every lever is exercised against its failure mode, not only its speedup:
   the stat filter against a same-size edit, the snapshot against a hash
   write, single-flight against a failing leader."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan.hashes :as hashes]
            [hive-carto.cartography.staleness :as staleness]
            [hive-carto.cartography.staleness.stat-cache :as sc]))

(use-fixtures :each
  (fn [t]
    (sc/clear-stats!)
    (sc/invalidate-stored!)
    (try (t)
         (finally
           (sc/clear-stats!)
           (sc/invalidate-stored!)))))

(defn- temp-file
  "A temp file holding `content`, its mtime set `age-ms` into the past."
  [content age-ms]
  (let [f (java.io.File/createTempFile "stat-cache" ".clj")]
    (.deleteOnExit f)
    (spit f content)
    (.setLastModified f (- (System/currentTimeMillis) (long age-ms)))
    (.getAbsolutePath f)))

(defn- counting
  "[f calls-atom]: `f` wraps `hashes/file-content-hash` and counts calls."
  []
  (let [calls (atom 0)]
    [(fn [p] (swap! calls inc) (hashes/file-content-hash p)) calls]))

;; =============================================================================
;; stat-hash
;; =============================================================================

(deftest an-unchanged-old-file-is-hashed-once
  (let [path          (temp-file "(ns a)" 60000)
        [hash-fn calls] (counting)]
    (is (= (hashes/file-content-hash path) (sc/stat-hash hash-fn path)))
    (is (= (hashes/file-content-hash path) (sc/stat-hash hash-fn path)))
    (is (= 1 @calls) "the second answer came from (mtime, size)")))

(deftest a-changed-file-is-rehashed
  (testing "different size"
    (let [path (temp-file "(ns a)" 60000)
          before (sc/stat-hash path)]
      (spit path "(ns a) (def longer 1)")
      (.setLastModified (java.io.File. ^String path) (- (System/currentTimeMillis) 30000))
      (is (not= before (sc/stat-hash path)))
      (is (= (hashes/file-content-hash path) (sc/stat-hash path)))))
  (testing "same size, different mtime"
    (let [path (temp-file "(ns a)" 60000)
          before (sc/stat-hash path)]
      (spit path "(ns b)")
      (.setLastModified (java.io.File. ^String path) (- (System/currentTimeMillis) 30000))
      (is (not= before (sc/stat-hash path))))))

(deftest a-same-size-edit-inside-the-racy-window-is-never-missed
  (testing "a file hashed right after it was written is rehashed every time,
            so an edit that keeps both mtime and size still shows"
    (let [path           (temp-file "(ns a)" 0)
          [hash-fn calls] (counting)
          mtime          (.lastModified (java.io.File. ^String path))
          before         (sc/stat-hash hash-fn path)]
      (spit path "(ns b)")
      (.setLastModified (java.io.File. ^String path) mtime)
      (is (not= before (sc/stat-hash hash-fn path)))
      (is (= 2 @calls)))))

(deftest a-missing-file-hashes-to-nil-and-is-not-cached
  (let [path (temp-file "(ns a)" 60000)]
    (is (some? (sc/stat-hash path)))
    (.delete (java.io.File. ^String path))
    (is (nil? (sc/stat-hash path)))))

;; =============================================================================
;; stored-hashes
;; =============================================================================

(deftest the-stored-snapshot-is-reused-until-invalidated
  (let [calls  (atom 0)
        loader (fn [_] (swap! calls inc) {"/a.clj" "sha"})
        opts   {:scope "s" :hash-tag "hash"}]
    (is (= {"/a.clj" "sha"} (sc/stored-hashes loader opts)))
    (sc/stored-hashes loader opts)
    (is (= 1 @calls))
    (sc/invalidate-stored!)
    (sc/stored-hashes loader opts)
    (is (= 2 @calls) "a hash write drops the snapshot")))

(deftest a-snapshot-is-keyed-by-scope-tier-and-loader
  (let [a (fn [_] {:from :a})
        b (fn [_] {:from :b})]
    (is (= {:from :a} (sc/stored-hashes a {:scope "s"})))
    (is (= {:from :b} (sc/stored-hashes b {:scope "s"})) "another loader never reads a's snapshot")
    (is (= {:from :b} (sc/stored-hashes b {:scope "s" :hash-tag "polyglot"})))))

(deftest a-hash-write-patches-the-snapshot-instead-of-dropping-it
  (let [calls  (atom 0)
        loader (fn [_] (swap! calls inc) {"/a.clj" "a1" "/b.clj" "b1"})
        opts   {:scope "s"}]
    (sc/stored-hashes loader opts)
    (sc/patch-stored! "s" nil {:upserts {"/a.clj" "a2" "/c.clj" "c1"} :removed #{"/b.clj"}})
    (is (= {"/a.clj" "a2" "/c.clj" "c1"} (sc/stored-hashes loader opts)))
    (is (= 1 @calls) "the write did not cost a store read")))

(deftest a-patch-touches-only-its-scope-and-tier
  (let [m     {["s" "hash" :l]       {:at 1 :value {"/a" "1"}}
               ["s" "polyglot" :l]   {:at 1 :value {"/p" "1"}}
               ["s@wt" "hash" :l]    {:at 1 :value {"/w" "1"}}
               ["other" "hash" :l]   {:at 1 :value {"/o" "1"}}
               ["s-other" "hash" :l] {:at 1 :value {"/x" "1"}}}
        delta {:upserts {"/a" "2"} :removed #{}}]
    (testing "a named write patches its own tier and drops its worktrees"
      (is (= {["s" "hash" :l]       {:at 1 :value {"/a" "2"}}
              ["s" "polyglot" :l]   {:at 1 :value {"/p" "1"}}
              ["other" "hash" :l]   {:at 1 :value {"/o" "1"}}
              ["s-other" "hash" :l] {:at 1 :value {"/x" "1"}}}
             (sc/patch-snapshots m "s" nil delta))))
    (testing "an unnamed write drops the whole scope family, nothing else"
      (is (= #{["other" "hash" :l] ["s-other" "hash" :l]}
             (set (keys (sc/patch-snapshots m "s" "hash" nil))))))))

(deftest an-unknown-write-drops-the-snapshot
  (let [calls  (atom 0)
        loader (fn [_] (swap! calls inc) {"/a.clj" "a1"})]
    (sc/stored-hashes loader {:scope "s"})
    (sc/patch-stored! "s" nil nil)
    (sc/stored-hashes loader {:scope "s"})
    (is (= 2 @calls))))

(deftest a-load-that-overlaps-a-write-is-not-kept
  (let [calls  (atom 0)
        loader (fn [_]
                 (when (= 1 (swap! calls inc))
                   (sc/patch-stored! "s" nil {:upserts {"/a.clj" "new"} :removed #{}}))
                 {"/a.clj" "old"})]
    (sc/stored-hashes loader {:scope "s"})
    (sc/stored-hashes loader {:scope "s"})
    (is (= 2 @calls) "the answer read before the write was not cached")))

(deftest the-cache-scope-names-the-snapshot-the-writers-patch
  (let [calls  (atom 0)
        loader (fn [_] (swap! calls inc) {"/a.clj" "a1"})
        opts   {:scope "/abs/path/to/s" :cache-scope "s"}]
    (sc/stored-hashes loader opts)
    (sc/patch-stored! "s" nil {:upserts {"/a.clj" "a2"} :removed #{}})
    (is (= {"/a.clj" "a2"} (sc/stored-hashes loader opts)))
    (is (= 1 @calls))))

(deftest hash-write-delta-names-what-a-write-changed
  (is (= {:upserts {"/a" "1"} :removed #{"/gone" "/member"}}
         (hashes/hash-write-delta {"/a" "1"} {:added 1 :migrated? false
                                              :deleted-paths #{"/gone"}
                                              :disowned-paths #{"/member"}})))
  (is (nil? (hashes/hash-write-delta {"/a" "1"} nil)) "a failed write is unknown")
  (is (nil? (hashes/hash-write-delta {"/a" "1"} {:migrated? true :deleted-paths #{}}))
      "a legacy migration is unknown"))

;; =============================================================================
;; single-flight
;; =============================================================================

(deftest concurrent-callers-share-one-computation
  (let [calls   (atom 0)
        gate    (promise)
        f       (fn [] (swap! calls inc) @gate :answer)
        callers (doall (repeatedly 8 #(future (sc/single-flight :k f))))]
    (Thread/sleep 100)
    (deliver gate true)
    (is (= (repeat 8 :answer) (map deref callers)))
    (is (= 1 @calls))
    (testing "nothing is cached once the flight lands"
      (sc/single-flight :k f)
      (is (= 2 @calls)))))

(deftest a-failing-leader-fails-its-waiters-and-clears-the-flight
  (let [gate    (promise)
        leader  (future (try (sc/single-flight :boom (fn [] @gate (throw (ex-info "store down" {}))))
                             (catch Exception e (ex-message e))))
        _       (Thread/sleep 50)
        waiter  (future (try (sc/single-flight :boom (fn [] :never))
                             (catch Exception e (ex-message e))))]
    (Thread/sleep 50)
    (deliver gate true)
    (is (= "store down" @leader))
    (is (= "store down" @waiter))
    (is (= :fresh (sc/single-flight :boom (constantly :fresh))))))

;; =============================================================================
;; The cheap probe answers what the hashing probe answers
;; =============================================================================

(deftest query-stale-cheap-agrees-with-query-stale
  (let [fresh    (temp-file "(ns fresh)" 60000)
        modified (temp-file "(ns modified)" 60000)
        deleted  (temp-file "(ns deleted)" 60000)
        added    (temp-file "(ns added)" 60000)
        stored   {fresh    (hashes/file-content-hash fresh)
                  modified "not-its-sha"
                  deleted  (hashes/file-content-hash deleted)}
        _        (.delete (java.io.File. ^String deleted))
        walk     (fn [_ _] #{fresh modified added})
        exact    (with-redefs [query/get-stored-hashes (fn [_] stored)]
                   (query/query-stale {:scope "s" :walk-fn walk}))
        cheap    (with-redefs [query/get-stored-hashes (fn [_] stored)]
                   (staleness/query-stale-cheap {:scope "s" :walk-fn walk}))]
    (is (= (set (:stale-files exact)) (set (:stale-files cheap))))
    (is (= #{{:file modified :change :modified}
             {:file deleted :change :deleted}
             {:file added :change :added}}
           (set (:stale-files cheap))))
    (is (= (dissoc exact :stale-files) (dissoc cheap :stale-files)))))
