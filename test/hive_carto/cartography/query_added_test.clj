;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query-added-test
  "Regression coverage for `query-stale` false-negative on newly-added
   files.

   Bug: after a successful scan, creating a NEW file inside the scope's
   source roots did NOT make it appear in `:stale-files`, because the
   detector only iterated stored hashes — it never walked the
   filesystem for additions. The :deleted side already worked
   (file-content-hash returns nil), but :added was structurally
   missing.

   Fix: query-stale walks `source-roots` of the scope (deps.edn :paths
   or `src/` fallback) and emits `{:change :added}` for each disk file
   that has no stored hash. Roots are resolved from the scope's
   directory — NOT cwd — so detection works when scope ≠ caller cwd.

   Same in-memory store stub as query-stale-disk-test: mirrors the
   qdrant payload projection (drops :content) so the bug remains
   reproducible against an in-memory backend.

   The scope passed to query-stale here is the **absolute path of the
   tempdir** so `resolve-scope-dir` resolves to disk and the filesystem
   walk runs against the test fixture rather than the live HCR tree."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.java.io :as io]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.query :as query]))

;; =============================================================================
;; Tempdir fixture (scope = abs path of tempdir → fs walk runs)
;; =============================================================================

(def ^:dynamic *tmpdir* nil)

(defn- mk-tmpdir! []
  (let [d (java.nio.file.Files/createTempDirectory
            "carto-added-test"
            (into-array java.nio.file.attribute.FileAttribute []))]
    (.toFile d)))

(defn- rm-rf! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (rm-rf! c)))
  (.delete f))

(defn with-tmpdir [t]
  (let [d (mk-tmpdir!)]
    (try
      ;; Default scope layout: <tmpdir>/src/ — exercises the `src/`
      ;; fallback branch of source-roots when no deps.edn is present.
      (.mkdirs (io/file d "src"))
      (binding [*tmpdir* d] (t))
      (finally (rm-rf! d)))))

(use-fixtures :each with-tmpdir)

(defn- write-src!
  "Write a file under <tmpdir>/src/<rel>. Returns absolute path."
  [rel content]
  (let [f (io/file *tmpdir* "src" rel)]
    (io/make-parents f)
    (spit f content)
    (.getAbsolutePath f)))

(defn- scope-path [] (.getAbsolutePath ^java.io.File *tmpdir*))

;; =============================================================================
;; In-memory store stub — same projection contract as query_stale_disk_test
;; (drops :content on query) so the test is honest about the qdrant
;; payload-includes restriction in production.
;; =============================================================================

(defn- make-store-atom [] (atom {}))

(defn- stub-add! [store-atom entry]
  (let [id (or (:id entry) "")]
    (swap! store-atom assoc id (assoc entry :id id))
    id))

(defn- stub-delete! [store-atom id]
  (swap! store-atom dissoc id)
  nil)

(defn- stub-query [store-atom tags]
  (->> (vals @store-atom)
       (filter (fn [e] (every? (set (:tags e)) tags)))
       (mapv #(dissoc % :content))))

(defn- store-bundle [a]
  {:query   (fn [tags] (stub-query a tags))
   :add!    (fn [entry] (stub-add! a entry))
   :delete! (fn [id] (stub-delete! a id))})

(defn- run-with-stub
  "Redirect query/get-stored-hashes at store-atom while running thunk.
   The fs-walk path inside query-stale is NOT redirected — that's the
   subject under test. Only the storage read is stubbed."
  [store-atom thunk]
  (with-redefs [query/get-stored-hashes
                (fn [_params]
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

(defn- seed-hashes!
  "Persist the {file → sha} map via the production store-hashes!*."
  [store paths]
  (let [hashes (into {} (map (fn [p] [p (scan/file-content-hash p)])) paths)]
    (scan/store-hashes!* (store-bundle store) hashes (scope-path))
    hashes))

;; =============================================================================
;; Tests
;; =============================================================================

(deftest added-file-marks-as-added
  (testing "Creating a new file under scope src/ -> :added in :stale-files"
    (let [path-a   (write-src! "a.clj" "(ns a)")
          path-b   (write-src! "b.clj" "(ns b)")
          store    (make-store-atom)]
      (seed-hashes! store [path-a path-b])
      ;; Add a new file AFTER the seed — it has no stored hash.
      (let [path-c (write-src! "c.clj" "(ns c)")]
        (run-with-stub store
          (fn []
            (let [r           (query/query-stale {:scope (scope-path)})
                  stale-files (:stale-files r)
                  c-entry     (some #(when (= path-c (:file %)) %) stale-files)]
              (is (= 2 (:total-tracked r))
                  "Two files were seeded; the new file is not yet tracked")
              (is (= 1 (:changed-count r))
                  "Exactly one new file (c.clj) reports stale")
              (is (some? c-entry) "c.clj must appear in :stale-files")
              (is (= :added (:change c-entry))
                  "New file -> :added (symmetric to :deleted)")
              (is (not (some #(= path-a (:file %)) stale-files))
                  "a.clj is unchanged and must NOT appear")
              (is (not (some #(= path-b (:file %)) stale-files))
                  "b.clj is unchanged and must NOT appear"))))))))

(deftest added-detection-respects-deps-edn-paths
  (testing "deps.edn :paths overrides the src/ fallback"
    ;; Layout: <tmpdir>/code/foo.clj + deps.edn :paths ["code"].
    ;; Without honoring deps.edn, the fs walk would target src/ and miss
    ;; the new file → :added would not fire.
    (let [code-dir (io/file *tmpdir* "code")
          _        (.mkdirs code-dir)
          _        (spit (io/file *tmpdir* "deps.edn") "{:paths [\"code\"]}")
          path-a   (let [f (io/file code-dir "a.clj")]
                     (spit f "(ns a)") (.getAbsolutePath f))
          store    (make-store-atom)]
      (seed-hashes! store [path-a])
      (let [path-b (let [f (io/file code-dir "b.clj")]
                     (spit f "(ns b)") (.getAbsolutePath f))]
        (run-with-stub store
          (fn []
            (let [r       (query/query-stale {:scope (scope-path)})
                  added   (filter #(= :added (:change %)) (:stale-files r))]
              (is (= 1 (count added))
                  "Walk should pick up b.clj from deps.edn :paths")
              (is (= path-b (:file (first added)))))))))))

(defn- write-root!
  [root rel content]
  (let [f (io/file *tmpdir* root rel)]
    (io/make-parents f)
    (spit f content)
    (.getAbsolutePath f)))

(deftest added-detection-respects-alias-extra-paths
  (testing "deps.edn alias :extra-paths are walked for new test/dev files"
    (spit (io/file *tmpdir* "deps.edn")
          "{:paths [\"src\"] :aliases {:test {:extra-paths [\"test\"]} :dev {:extra-paths [\"dev\"]}}}")
    (let [path-a (write-src! "a.clj" "(ns a)")
          store  (make-store-atom)]
      (seed-hashes! store [path-a])
      (let [path-t (write-root! "test" "a_test.clj" "(ns a-test)")
            path-d (write-root! "dev" "user.clj" "(ns user)")]
        (run-with-stub store
          (fn []
            (let [r     (query/query-stale {:scope (scope-path)})
                  added (set (map :file (filter #(= :added (:change %))
                                                (:stale-files r))))]
              (is (contains? added path-t))
              (is (contains? added path-d)))))))))

(deftest scope-dir-resolution-prefers-the-repairing-resolver
  ;; A nil from resolve-scope-dir becomes :added-detection :roots-unresolved,
  ;; which disables added-file detection for the WHOLE scope while still
  ;; reporting changed-count 0. Measured live: `query-project-by-id
  ;; "hive-carto"` answered nil while `config/scope->project-dir` answered
  ;; the right path, because only the latter refreshes a cold project tree.
  (let [resolve-scope-dir #'query/resolve-scope-dir
        scope->dir        (requiring-resolve
                           'hive-carto.cartography.config/scope->project-dir)
        tmp               (str *tmpdir*)]

    (testing "an existing absolute path passes straight through"
      (is (= tmp (resolve-scope-dir tmp))))

    (testing "a project-id the tree has not indexed YET still resolves"
      (with-redefs-fn {scope->dir (fn [_] tmp)}
        (fn [] (is (= tmp (resolve-scope-dir "not-yet-indexed"))))))

    (testing "the <hive-root>/<id> GUESS is refused when it is not a real dir"
      (with-redefs-fn {scope->dir (fn [_] "/nonexistent/guessed/path")}
        (fn [] (is (nil? (resolve-scope-dir "nowhere"))
                   "walking a guessed path would report phantom :added files"))))

    (testing "a non-existent absolute path is not accepted either"
      (is (nil? (resolve-scope-dir "/nonexistent/abs/path"))))))

(deftest added-detection-defaults-include-dev
  (testing "config-less projects walk dev/ as well as src/test"
    (let [path-a (write-src! "a.clj" "(ns a)")
          store  (make-store-atom)]
      (seed-hashes! store [path-a])
      (let [path-d (write-root! "dev" "scratch.clj" "(ns scratch)")]
        (run-with-stub store
          (fn []
            (let [r     (query/query-stale {:scope (scope-path)})
                  added (set (map :file (filter #(= :added (:change %))
                                                (:stale-files r))))]
              (is (contains? added path-d)))))))))

(deftest no-stored-hashes-still-short-circuits
  (testing "Empty stored-hashes preserves the cold-scope UX message"
    ;; Even though the fs walk would otherwise find files, the cold
    ;; branch is preserved — staleness detection requires a baseline.
    (write-src! "a.clj" "(ns a)")
    (let [store (make-store-atom)]
      (run-with-stub store
        (fn []
          (let [r (query/query-stale {:scope (scope-path)})]
            (is (= 0 (:total-tracked r)))
            (is (= 0 (:changed-count r)))
            (is (empty? (:stale-files r)))
            (is (string? (:message r))
                "Cold path returns the run-scan-first hint")))))))

(deftest unresolvable-scope-skips-fs-walk
  (testing "Scope that does not resolve to a directory -> only stored-hash
            comparison runs (no NPE, no false :added)"
    ;; 'no-such-scope-xyz' is not absolute and not in any project tree,
    ;; so resolve-scope-dir returns nil → fs-set is nil → no :added.
    (let [path-a (write-src! "a.clj" "(ns a)")
          store  (make-store-atom)]
      (seed-hashes! store [path-a])
      (run-with-stub store
        (fn []
          (let [r (query/query-stale {:scope "no-such-scope-xyz"})]
            (is (= 1 (:total-tracked r)))
            (is (= 0 (:changed-count r))
                "No fs walk happens; modified+deleted detection still works")
            (is (empty? (filter #(= :added (:change %))
                                (:stale-files r))))))))))

;; =============================================================================
;; Property test: forall (N existing + M added + K deleted) classifies
;; exactly N+M+K changes correctly.
;; =============================================================================

(deftest property-add-modify-delete-counts
  (testing "Count invariants hold across N existing × M added × K deleted"
    ;; N=0 deliberately omitted: query-stale short-circuits the empty
    ;; baseline with the run-scan-first message; that branch is
    ;; covered by no-stored-hashes-still-short-circuits and is
    ;; intentionally NOT subject to this property.
    (doseq [[n m k] [[3 0 0]
                     [3 1 0]
                     [3 0 1]
                     [3 2 1]
                     [5 3 2]
                     [1 1 1]]]
      (testing (str "N=" n " M=" m " K=" k)
        ;; Fresh tmpdir per case — `src/` walk is scope-wide, so
        ;; sharing *tmpdir* across iterations leaks files between
        ;; cases and inflates :added counts.
        (let [tmp     (mk-tmpdir!)
              src-dir (io/file tmp "src")
              _       (.mkdirs src-dir)]
          (try
            (let [existing (mapv (fn [i]
                                   (let [f (io/file src-dir (str "ex-" i ".clj"))]
                                     (spit f (str "(ns ex" i ")"))
                                     (.getAbsolutePath f)))
                                 (range n))
                  store    (make-store-atom)]
              (when (seq existing)
                (seed-hashes! store existing))
              (doseq [i (range m)]
                (let [f (io/file src-dir (str "new-" i ".clj"))]
                  (spit f (str "(ns new" i ")"))))
              (doseq [p (take k existing)]
                (.delete (io/file p)))
              (run-with-stub store
                (fn []
                  (let [r       (query/query-stale {:scope (.getAbsolutePath tmp)})
                        by-kind (group-by :change (:stale-files r))]
                    (is (= n (:total-tracked r))
                        "total-tracked == N (the seeded count)")
                    (is (= (+ m k) (:changed-count r))
                        "changed-count == M (added) + K (deleted)")
                    (is (= m (count (:added by-kind))) "exactly M :added")
                    (is (= k (count (:deleted by-kind))) "exactly K :deleted")
                    (is (zero? (count (:modified by-kind)))
                        "no spurious :modified — content is untouched")))))
            (finally (rm-rf! tmp))))))))
