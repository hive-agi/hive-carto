;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store-self-heal-test
  "CARTO-JOURNAL-HARDEN, through the store port.

   1. The journal path is absolute and does not follow a cwd change.
   2. A journaled write against a store whose directory was deleted under the
      open connection (datahike: \"Branch head vanished from the store\")
      reopens the store once and retries once; when the retry fails too, the
      error surfaces.

   Every case runs on a FILE store in its own temp dir."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [datahike.api :as d]
            [hive-carto.artisan.action-algebra.store :as store]))

(defn- temp-dir! []
  (.toFile (java.nio.file.Files/createTempDirectory
            "carto-journal-heal" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defn- with-property
  "Call `f` with system property `k` set to `v` (nil clears it), restoring the
   previous value afterwards."
  [k v f]
  (let [old (System/getProperty k)]
    (if v (System/setProperty k v) (System/clearProperty k))
    (try (f)
         (finally (if old (System/setProperty k old) (System/clearProperty k))))))

(use-fixtures :each
  (fn [t] (store/reset-for-test!) (try (t) (finally (store/reset-for-test!)))))

(deftest the-default-journal-path-is-absolute
  (testing "the init-time default handed to datahike is absolute"
    (is (.isAbsolute (io/file ^String (store/current-db-path)))
        (pr-str (store/current-db-path))))
  (testing "the carto data-dir port places the journal under it"
    (let [dir (temp-dir!)]
      (try
        (with-property "hive.carto.data-dir" (.getPath dir)
          #(is (= (.getAbsolutePath (io/file dir "action-log" "datahike"))
                  (store/resolve-default-db-path))))
        (finally (delete-tree! dir)))))
  (testing "without the port, the fallback is still absolute"
    (with-property "hive.carto.data-dir" nil
      #(is (.isAbsolute (io/file ^String (store/resolve-default-db-path)))))))

(deftest a-cwd-change-does-not-move-the-store
  (let [a (temp-dir!) b (temp-dir!)]
    (try
      (with-property "user.dir" (.getPath a)
        (fn []
          (store/set-db-path! "journal/datahike")
          (let [pinned (store/current-db-path)]
            (is (= (.getAbsolutePath (io/file a "journal" "datahike")) pinned))
            (with-property "user.dir" (.getPath b)
              (fn []
                (is (= pinned (store/current-db-path))
                    "the path was resolved once; a later cwd change must not move it")
                (store/ensure-conn!)
                (store/set-ref! "probe" "c1")
                (is (= "c1" (store/ref-commit-id "probe")))
                (is (.exists (io/file pinned)) "the store landed at the pinned path")
                (is (not (.exists (io/file b "journal")))
                    "nothing was written under the new cwd"))))))
      (finally (store/reset-for-test!) (delete-tree! a) (delete-tree! b)))))

(deftest the-reset-default-does-not-follow-the-cwd
  (let [before (store/current-db-path)
        b      (temp-dir!)]
    (try
      (with-property "user.dir" (.getPath b)
        (fn []
          (store/reset-for-test!)
          (is (= before (store/current-db-path)))))
      (finally (delete-tree! b)))))

(deftest a-deleted-store-heals-on-the-next-journaled-write
  (let [dir  (temp-dir!)
        path (.getPath (io/file dir "action-log"))]
    (try
      (store/set-db-path! path)
      (store/ensure-conn!)
      (store/set-ref! "before" "c0")
      (is (= "c0" (store/ref-commit-id "before")))
      (delete-tree! (io/file path))
      (testing "precondition: the open connection now fails exactly as the live journal did"
        (let [e (try (d/transact (store/ensure-conn!) [{:ref/name "raw" :ref/commit-id "x"}])
                     nil
                     (catch Throwable t t))]
          (is (some? e) "a raw transact on the stale connection must fail")
          (is (store/branch-head-vanished? e) (some-> e .getMessage))))
      (testing "the next journaled write reopens the store and lands"
        (store/set-ref! "after" "c1")
        (is (= "c1" (store/ref-commit-id "after")))
        (is (.exists (io/file path)) "the store directory was recreated"))
      (testing "the healed store keeps journaling"
        (store/append-commit! {:commit/id "heal-1" :commit/snapshot {}})
        (is (= "heal-1" (:commit/id (store/load-commit "heal-1")))))
      (finally (store/reset-for-test!) (delete-tree! dir)))))

(deftest a-failed-retry-surfaces-the-error
  (let [dir  (temp-dir!)
        path (io/file dir "action-log")]
    (try
      (store/set-db-path! (.getPath path))
      (store/ensure-conn!)
      (store/set-ref! "before" "c0")
      (delete-tree! path)
      ;; A plain FILE where the store directory was: the reopen cannot
      ;; recreate the database, so the healing attempt fails too.
      (spit path "not a directory")
      (is (thrown? Throwable (store/set-ref! "after" "c1"))
          "a write whose heal-and-retry fails must throw, not report success")
      (finally (store/reset-for-test!) (delete-tree! dir)))))
