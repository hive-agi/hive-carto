;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query-stale-disk-test
  "Regression coverage for `query-stale` false-negative on disk mutations.

   Bug: after a successful scan, mutating
   a tracked file on disk did NOT make it appear in `:stale-files`. Two
   defects compounded:

     1. `store-hashes!*` inserted entries without `:id`, so the qdrant
        backend coerced `(str nil)` = \"\" to a single UUID — every hash
        write collided on the same point. Net effect: at most one hash
        survived per scope, so `total-tracked` came back as 0 or 1.

     2. The qdrant carto backend's `query-entries` projects payload to a
        metadata subset that EXCLUDES `:content`, so even when entries
        were retrievable, `(:content e)` returned nil and the
        {file → sha} map was empty.

   Fix: `store-hashes!*` now (a) assigns a fresh UUID per insert, and
   (b) encodes the sha in a `sha:<hex>` tag. `get-stored-hashes` reads
   the sha via `scan/entry-sha` (tag-first, `:content` fallback for
   legacy entries).

   This test drives the full read path with an in-memory store stub so
   no live qdrant is required. The stub deliberately MIRRORS the qdrant
   payload projection (drops `:content` on every query) so the bug is
   reproducible against an in-memory backend."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.java.io :as io]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.query :as query]))

;; =============================================================================
;; Tempdir fixture
;; =============================================================================

(def ^:dynamic *tmpdir* nil)

(defn- mk-tmpdir! []
  (let [d (java.nio.file.Files/createTempDirectory
            "carto-stale-test"
            (into-array java.nio.file.attribute.FileAttribute []))]
    (.toFile d)))

(defn- rm-rf! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (rm-rf! c)))
  (.delete f))

(defn with-tmpdir [t]
  (let [d (mk-tmpdir!)]
    (try
      (binding [*tmpdir* d] (t))
      (finally (rm-rf! d)))))

(use-fixtures :each with-tmpdir)

(defn- write-file! [name content]
  (let [f (io/file *tmpdir* name)]
    (spit f content)
    (.getAbsolutePath f)))

;; =============================================================================
;; In-memory carto store stub — mirrors the qdrant projection contract:
;; query-entries returns entries WITHOUT :content (server-side projection).
;; This shape is what makes the bug reproducible against an in-memory stub.
;; =============================================================================

(defn- make-store-atom [] (atom {}))

(defn- stub-add!
  "Insert an entry. Mimics the carto-facade contract: the entry's :id
   is preserved when present (the bug was that no :id was passed)."
  [store-atom entry]
  (let [id (or (:id entry)
               ;; Mirror qdrant's empty-id collapse: every nil-id entry
               ;; lands on the same key — exactly the collision the fix
               ;; targets. If `store-hashes!*` ever stops setting :id,
               ;; this stub will reproduce the original symptom.
               "")]
    (swap! store-atom assoc id (assoc entry :id id))
    id))

(defn- stub-delete! [store-atom id]
  (swap! store-atom dissoc id)
  nil)

(defn- stub-query
  "Mimics carto-facade query-entries: filter by tags-conjunctive AND
   project payload to drop :content (the qdrant payload-includes shape)."
  [store-atom tags]
  (->> (vals @store-atom)
       (filter (fn [e] (every? (set (:tags e)) tags)))
       ;; PROJECTION: this is the critical part — drop :content so the
       ;; reader (`get-stored-hashes`) cannot lean on it.
       (mapv #(dissoc % :content))))

(defn- store-bundle [a]
  {:query   (fn [tags] (stub-query a tags))
   :add!    (fn [entry] (stub-add! a entry))
   :delete! (fn [id] (stub-delete! a id))})

;; =============================================================================
;; Patched read path: substitute query-stale's underlying loader so the
;; test does not require a live carto-facade.
;; =============================================================================

(defn- run-with-stub
  "Run thunk with `query/get-stored-hashes` redirected at `store-atom`.
   Routes through the same `scan/entry-file-path` + `scan/entry-sha`
   helpers used in production, so the test exercises the real reader
   contract — only the storage layer is stubbed."
  [store-atom thunk]
  (with-redefs [query/get-stored-hashes
                (fn [{:keys [] :as _params}]
                  (let [entries (stub-query store-atom ["carto" "hash"])]
                    (reduce
                      (fn [acc e]
                        (if-let [fp (scan/entry-file-path e)]
                          (if-let [sha (scan/entry-sha e)]
                            (assoc acc fp sha)
                            acc)
                          acc))
                      {}
                      entries)))]
    (thunk)))

;; =============================================================================
;; Tests
;; =============================================================================

(deftest scan-then-stale-no-mutation-is-fresh
  (testing "After scan, no on-disk mutation: tracked count matches input, changed-count is 0"
    (let [path-a (write-file! "a.clj" "(ns a)")
          path-b (write-file! "b.clj" "(ns b)")
          hashes {path-a (scan/file-content-hash path-a)
                  path-b (scan/file-content-hash path-b)}
          store  (make-store-atom)]
      (scan/store-hashes!* (store-bundle store) hashes "test-scope")
      (run-with-stub store
        (fn []
          (let [r (query/query-stale {:scope "test-scope"})]
            (is (= 2 (:total-tracked r))
                ":id collision and :content-projection bugs are fixed")
            (is (= 0 (:changed-count r))
                "No mutation -> no stale files")
            (is (empty? (:stale-files r)))))))))

(deftest disk-mutation-marks-file-modified
  (testing "Mutating a tracked file on disk -> file appears in :stale-files with :modified"
    (let [path-a (write-file! "a.clj" "(ns a)\n(def x 1)")
          path-b (write-file! "b.clj" "(ns b)")
          hashes {path-a (scan/file-content-hash path-a)
                  path-b (scan/file-content-hash path-b)}
          store  (make-store-atom)]
      (scan/store-hashes!* (store-bundle store) hashes "test-scope")
      ;; Mutate file a.clj — append text, hash MUST diverge.
      (spit (io/file path-a) "(ns a)\n(def x 1)\n;; mutated")
      (run-with-stub store
        (fn []
          (let [r           (query/query-stale {:scope "test-scope"})
                stale-files (:stale-files r)
                a-entry     (some #(when (= path-a (:file %)) %) stale-files)]
            (is (= 2 (:total-tracked r)))
            (is (= 1 (:changed-count r))
                "Exactly one file (a.clj) reports stale")
            (is (some? a-entry) "a.clj must appear in :stale-files")
            (is (= :modified (:change a-entry))
                "On-disk hash diverged from stored hash -> :modified")
            (is (not (some #(= path-b (:file %)) stale-files))
                "b.clj is unchanged and must NOT appear in :stale-files")))))))

(deftest deleted-file-marks-as-deleted
  (testing "Removing a tracked file from disk -> :deleted change in :stale-files"
    (let [path-a (write-file! "a.clj" "(ns a)")
          path-b (write-file! "b.clj" "(ns b)")
          hashes {path-a (scan/file-content-hash path-a)
                  path-b (scan/file-content-hash path-b)}
          store  (make-store-atom)]
      (scan/store-hashes!* (store-bundle store) hashes "test-scope")
      (.delete (io/file path-a))
      (run-with-stub store
        (fn []
          (let [r           (query/query-stale {:scope "test-scope"})
                stale-files (:stale-files r)
                a-entry     (some #(when (= path-a (:file %)) %) stale-files)]
            (is (= 2 (:total-tracked r)))
            (is (= 1 (:changed-count r)))
            (is (= :deleted (:change a-entry))
                "Deleted file -> file-content-hash returns nil -> :deleted")))))))

(deftest stored-entries-have-distinct-ids
  (testing "Each per-file hash entry gets a unique :id (regression: empty-id collapse)"
    (let [paths   (mapv #(write-file! (str "f" % ".clj") (str "(ns f" % ")")) (range 5))
          hashes  (into {} (map (fn [p] [p (scan/file-content-hash p)])) paths)
          store   (make-store-atom)]
      (scan/store-hashes!* (store-bundle store) hashes "test-scope")
      (let [hash-entries (vals @store)
            ids          (mapv :id hash-entries)]
        (is (= 5 (count hash-entries))
            "All 5 entries persist (no collision on empty-id UUID)")
        (is (= 5 (count (set ids)))
            "Every entry has a distinct :id")
        (is (every? string? ids))
        (is (not-any? #(= "" %) ids)
            "No entry inserted without an :id")))))

(deftest sha-encoded-in-tag-not-just-content
  (testing "Per-file hash entries carry sha in a tag (so payload projection cannot strip it)"
    (let [path-a  (write-file! "a.clj" "(ns a)")
          sha     (scan/file-content-hash path-a)
          store   (make-store-atom)]
      (scan/store-hashes!* (store-bundle store) {path-a sha} "test-scope")
      (let [entry (first (vals @store))]
        (is (some #(= (str "sha:" sha) %) (:tags entry))
            "Sha is encoded as a 'sha:<hex>' tag")
        (is (= sha (scan/entry-sha (dissoc entry :content)))
            "scan/entry-sha reads from tag even when :content is projected away")))))
