;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store-gc-test
  "Storage GC of the action-log store, through
   the store port on a FILE store in its own temp dir.

   Opening the store starts one GC pass in the background, at most once per
   interval. The pass is bounded (a stalled GC is reported :timeout and the
   open never waits on it) and fail-soft (a throwing GC is logged and
   reported; the store keeps working)."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.action-algebra.store :as store]))

(defn- temp-dir! []
  (.toFile (java.nio.file.Files/createTempDirectory
            "carto-action-log-gc" (make-array java.nio.file.attribute.FileAttribute 0))))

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

(defn- with-store
  "Open a file store under a fresh temp dir with gc `policy` (no start delay
   unless the policy names one), call `(f path)`."
  [policy f]
  (let [dir  (temp-dir!)
        path (.getPath (io/file dir "action-log" "datahike"))]
    (try
      (store/set-gc-policy! (merge {:delay-ms 0} policy))
      (store/set-db-path! path)
      (f (store/current-db-path))
      (finally
        (store/await-storage-gc 10000)
        (store/reset-for-test!)
        (delete-tree! dir)))))

(defn- commit! [id parent]
  (store/with-history-lock
    (store/append-commit! {:commit/id id :commit/parent-id parent
                           :commit/snapshot {"src/a.clj" (str "(ns a) ;; " id)}})
    (store/advance-head! parent id)))

(deftest opening-the-store-collects-garbage-once-and-logs-sizes
  (with-store {:min-age-ms 0 :keep-days 0}
    (fn [path]
      (store/ensure-conn!)
      (store/await-storage-gc 30000)
      (doseq [[id parent] [["c1" nil] ["c2" "c1"] ["c3" "c2"]]] (commit! id parent))
      (testing "a reopen inside the interval starts no second pass"
        (let [before (store/last-storage-gc)]
          (store/reset-store!)
          (store/await-storage-gc 30000)
          (is (identical? before (store/last-storage-gc)))))
      (testing "once the stamp is stale, a reopen runs the real datahike GC"
        (spit (store/gc-stamp-file path) "0")
        (store/reset-store!)
        (let [r (store/await-storage-gc 60000)]
          (is (= :done (:status r)) (pr-str r))
          (is (pos? (:removed r)) "superseded index nodes are collected")
          (is (every? #(contains? r %) [:before :after :remove-before :ms]))
          (is (<= (get-in r [:after :files]) (get-in r [:before :files])))))
      (testing "the log is intact after the GC"
        (is (= "c3" (:commit/id (store/head-commit))))
        (is (= ["c1" "c2" "c3"] (mapv :commit/id (store/load-log))))
        (commit! "c4" "c3")
        (is (= "c4" (:commit/id (store/head-commit))))))))

(deftest a-stalled-gc-never-blocks-the-open
  (let [release (promise)
        calls   (atom 0)]
    (try
      (with-store {:timeout-ms 200
                   :gc-fn (fn [_ _ _] (swap! calls inc) (future @release #{}))}
        (fn [_]
          (let [t0 (System/currentTimeMillis)]
            (store/ensure-conn!)
            (is (< (- (System/currentTimeMillis) t0) 20000) "the open does not wait on the GC"))
          (commit! "c1" nil)
          (is (= "c1" (:commit/id (store/head-commit))) "writes land while the GC is stalled")
          (is (= :timeout (:status (store/await-storage-gc 10000))))
          (is (= 1 @calls))))
      (finally (deliver release true)))))

(deftest a-failing-gc-is-logged-not-thrown
  (with-store {:gc-fn (fn [_ _ _] (throw (ex-info "disk on fire" {})))}
    (fn [_]
      (store/ensure-conn!)
      (let [r (store/await-storage-gc 10000)]
        (is (= :error (:status r)))
        (is (= "disk on fire" (:error r))))
      (commit! "c1" nil)
      (is (= "c1" (:commit/id (store/head-commit))) "the store keeps working"))))

(deftest a-disabled-policy-runs-no-gc
  (let [calls (atom 0)]
    (with-store {:enabled? false :gc-fn (fn [_ _ _] (swap! calls inc) #{})}
      (fn [path]
        (store/ensure-conn!)
        (store/await-storage-gc 2000)
        (is (zero? @calls))
        (is (not (.exists (store/gc-stamp-file path))))))))

(deftest the-policy-defaults-to-a-shorter-window-than-the-kg
  (let [p (store/resolve-gc-policy)]
    (is (:enabled? p))
    (is (< (:keep-days p) 7))
    (is (pos? (:min-age-ms p)))))
