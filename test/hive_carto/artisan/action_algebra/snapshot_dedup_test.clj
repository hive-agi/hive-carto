;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.snapshot-dedup-test
  "Snapshot dedup (Action-Algebra Undo-History v2 Phase 1).

   The on-disk ActionLog snapshot is content-addressed: identical file
   bodies across commits collapse to one :blob/hash row by virtue of
   datahike's :db.unique/identity upsert. These tests pin the contract
   exhaustively:

     - identical snapshots share blobs
     - cross-commit per-file blob sharing
     - mutation-then-revert reuses the original blob
     - whitespace-different bytes keep their own blobs (byte-exact dedup,
       no normalization — undo must be byte-true)
     - ::absent sentinels never tx a blob
     - pre-dedup raw-string snapshots load unchanged (back-compat)
     - dedup-metrics counts the right things in the right direction"
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.artisan.action-algebra.store.blobs :as blobs]))

;; =============================================================================
;; Fixtures — fresh in-memory store per test
;; =============================================================================

(use-fixtures :each
  (fn [t]
    (store/reset-for-test!)
    (store/set-db-path! (store/make-mem-config (str (java.util.UUID/randomUUID))))
    (store/ensure-conn!)
    (try (t) (finally (store/reset-for-test!)))))

;; =============================================================================
;; Helpers
;; =============================================================================

(def ^:private absent
  :hive-carto.carto-editing.patch-apply/absent)

(defn- rf [qn file body]
  (patch/carto-patch :patch/replace-form {:qn qn :file file :new-body body}))

(defn- commit-with-snapshot
  "Append a synthetic commit whose only meaningful payload is `snapshot`."
  [id parent ts snapshot]
  (let [c (alog/make-commit
           {:id        id
            :parent-id parent
            :timestamp ts
            :patch     (rf "x/a" "/a.clj" "1")
            :inverse   (rf "x/a" "/a.clj" "1")
            :snapshot  snapshot})]
    (store/append-commit! c)
    c))

(defn- blob-rows []
  (store/query '[:find ?h ?c
                 :where [?b :blob/hash ?h] [?b :blob/content ?c]]))

(defn- blob-hashes []
  (set (map first (blob-rows))))

;; =============================================================================
;; Identical snapshots collapse to one blob set
;; =============================================================================

(deftest identical-snapshots-share-blobs
  (testing "two commits with byte-identical snapshots reference the same blobs"
    (let [snap {"/a.clj" "(defn g [] 1)\n"
                "/b.clj" "(defn h [] 2)\n"}]
      (commit-with-snapshot "c1" nil  #inst "2026-01-01" snap)
      (commit-with-snapshot "c2" "c1" #inst "2026-01-02" snap)
      (is (= 2 (count (blob-hashes)))
          "two distinct content bodies -> two blob rows, not four")
      (let [c1 (store/load-commit "c1")
            c2 (store/load-commit "c2")]
        (is (= snap (:commit/snapshot c1)) "c1 rehydrates byte-exact")
        (is (= snap (:commit/snapshot c2)) "c2 rehydrates byte-exact")))))

;; =============================================================================
;; Cross-commit, per-file blob sharing — different paths, same content
;; =============================================================================

(deftest cross-commit-shared-content-collapses-to-one-blob
  (testing "two commits whose snapshots touch DIFFERENT paths with the
            same body share the underlying blob — dedup is keyed by
            content, not by file path"
    (let [body "(defn g [] :same)\n"]
      (commit-with-snapshot "c1" nil  #inst "2026-01-01" {"/a.clj" body})
      (commit-with-snapshot "c2" "c1" #inst "2026-01-02" {"/b.clj" body})
      (is (= 1 (count (blob-hashes)))
          "identical content under different paths -> single blob"))))

;; =============================================================================
;; Mutation-then-revert reuses the original blob
;; =============================================================================

(deftest mutation-then-revert-shares-original-blob
  (testing "file goes v1 -> v2 -> v1; the 3rd commit's snapshot of v1
            re-interns the c1-era blob (same hash) instead of growing
            the blob table"
    (let [v1 "(defn g [] 1)\n"
          v2 "(defn g [] 2)\n"]
      (commit-with-snapshot "c1" nil  #inst "2026-01-01" {"/a.clj" v1})
      (commit-with-snapshot "c2" "c1" #inst "2026-01-02" {"/a.clj" v2})
      (commit-with-snapshot "c3" "c2" #inst "2026-01-03" {"/a.clj" v1})
      (is (= 2 (count (blob-hashes)))
          "v1 and v2 -> exactly two blobs, c3 reuses c1's row")
      (let [c1-hash (blobs/hash-content v1)
            c3-snap (:commit/snapshot (store/load-commit "c3"))]
        (is (contains? (blob-hashes) c1-hash))
        (is (= v1 (get c3-snap "/a.clj")) "c3 rehydrates the original content")))))

;; =============================================================================
;; Whitespace-different content stays distinct (byte-exact, no normalization)
;; =============================================================================

(deftest whitespace-different-content-not-collapsed
  (testing "snapshot dedup is byte-exact — a cosmetic whitespace diff
            generates a distinct blob. Normalization would break the
            byte-true undo guarantee (snapshot-restore must replay the
            literal bytes the file had pre-edit)."
    (let [v1 "(defn g [] 1)"
          v2 "(defn g  [] 1)"]
      (commit-with-snapshot "c1" nil  #inst "2026-01-01" {"/a.clj" v1})
      (commit-with-snapshot "c2" "c1" #inst "2026-01-02" {"/a.clj" v2})
      (is (= 2 (count (blob-hashes)))
          "two byte-distinct strings -> two blobs"))))

;; =============================================================================
;; ::absent sentinel never tx's a blob
;; =============================================================================

(deftest absent-sentinel-not-blobbed
  (testing "a snapshot value ::absent (file did not exist pre-edit) is
            preserved verbatim and contributes no blob row"
    (commit-with-snapshot "c1" nil #inst "2026-01-01"
                          {"/new.clj" absent})
    (is (zero? (count (blob-hashes))) "absent -> no blob")
    (is (= {"/new.clj" absent}
           (:commit/snapshot (store/load-commit "c1")))
        "absent rehydrates as the same sentinel"))
  (testing "mixed snapshot — absent + present"
    (commit-with-snapshot "c2" "c1" #inst "2026-01-02"
                          {"/new.clj"  absent
                           "/here.clj" "(ns here)\n"})
    (is (= 1 (count (blob-hashes))) "only the string content -> 1 blob")
    (is (= {"/new.clj"  absent
            "/here.clj" "(ns here)\n"}
           (:commit/snapshot (store/load-commit "c2"))))))

;; =============================================================================
;; Legacy (pre-dedup) raw-string snapshots load unchanged
;; =============================================================================

(deftest legacy-raw-string-snapshot-back-compat
  (testing "commits written before the dedup migration encoded
            :commit/snapshot-edn as {path -> raw-string}. Those values
            must continue to load byte-exact — the back-compat is per
            VALUE, so a freshly-written commit and a legacy commit can
            coexist in the same store."
    (let [c1-ent {:commit/id                 "legacy-1"
                  :commit/parent-id          ""
                  :commit/timestamp          #inst "2026-01-01"
                  :commit/applied?           true
                  :commit/reverted?          false
                  :commit/action-edn         "nil"
                  :commit/patch-edn          (pr-str (rf "x/a" "/a.clj" "1"))
                  :commit/inverse-edn        "nil"
                  :commit/inverse-action-edn "nil"
                  :commit/conformal-edn      "{}"
                  ;; pre-dedup shape: raw content under path
                  :commit/snapshot-edn       (pr-str {"/a.clj" "(ns legacy)\n"})}]
      (store/transact! [c1-ent])
      (let [loaded (store/load-commit "legacy-1")]
        (is (= {"/a.clj" "(ns legacy)\n"} (:commit/snapshot loaded))
            "raw-string snapshot value loads unchanged"))
      (is (zero? (count (blob-hashes)))
          "legacy commit contributes no blobs (it was written without the dedup path)"))))

;; =============================================================================
;; dedup-metrics shape + direction
;; =============================================================================

(deftest dedup-metrics-tracks-sharing
  (testing "with no commits the ratio is the empty-store identity (1.0)"
    (let [m (store/dedup-metrics)]
      (is (= 0 (:blobs/total m)))
      (is (= 0 (:refs/total m)))
      (is (= 1.0 (:dedup-ratio m)))
      (is (= 0 (:bytes-saved m)))))
  (testing "with N commits sharing one body, refs/blobs grows linearly
            in N, blobs stays at 1, dedup-ratio = N, bytes-saved scales"
    (let [body "(defn g [] :shared)\n"
          body-bytes (alength (.getBytes ^String body "UTF-8"))]
      (commit-with-snapshot "c1" nil  #inst "2026-01-01" {"/a.clj" body})
      (commit-with-snapshot "c2" "c1" #inst "2026-01-02" {"/b.clj" body})
      (commit-with-snapshot "c3" "c2" #inst "2026-01-03" {"/c.clj" body})
      (let [m (store/dedup-metrics)]
        (is (= 1 (:blobs/total m)))
        (is (= 3 (:refs/total m)))
        (is (= 3.0 (:dedup-ratio m)))
        (is (= body-bytes (:blobs/total-bytes m)))
        (is (= (* 3 body-bytes) (:refs/total-bytes m)))
        (is (= (* 2 body-bytes) (:bytes-saved m))
            "3 refs - 1 blob = 2 bodies' worth saved")))))
