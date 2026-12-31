;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.patch-scope-test
  "Containment gate: a patch may only touch paths under its scope's root.

   Regression for the cross-project stray write of 2026-07-22, where an
   unrelated application's namespace was created inside hive-mcp because the
   scope fell back to the server cwd and nothing checked the target path.

   Covered:
     C1 relative path resolves under the root
     C2 absolute path inside the root is canonicalized and allowed
     C3 absolute path outside the root is refused
     C4 ../ traversal out of the root is refused
     C5 qn-only op (no :file) passes through when require-file? is false
     C6 qn-only op is refused when require-file? is true
     C7 apply-patch! refuses an escaping create BEFORE touching the disk"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.java.io :as io]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.carto-editing.patch-scope :as ps]))

(defn- temp-root
  "Create a temp project dir and return it as a canonical File."
  []
  (let [d (java.io.File/createTempFile "carto-scope" "")]
    (.delete d)
    (.mkdirs (io/file d "src"))
    (.getCanonicalFile d)))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

;; =============================================================================
;; C1-C4 — path normalization + containment
;; =============================================================================

(deftest relative-path-resolves-under-root
  (let [root (temp-root)]
    (try
      (let [res (ps/normalize-file-under-root root "src/demo/a.clj")]
        (is (r/ok? res))
        (is (= (.getPath (io/file root "src/demo/a.clj")) (:ok res))))
      (finally (delete-tree! root)))))

(deftest absolute-path-inside-root-is-allowed
  (let [root (temp-root)]
    (try
      (let [target (.getPath (io/file root "src/demo/b.clj"))
            res    (ps/normalize-file-under-root root target)]
        (is (r/ok? res))
        (is (= target (:ok res))))
      (finally (delete-tree! root)))))

(deftest absolute-path-outside-root-is-refused
  (let [root (temp-root)]
    (try
      (let [res (ps/normalize-file-under-root root "/tmp/definitely-elsewhere.clj")]
        (is (r/err? res))
        (is (= :patch/outside-scope (:error res)))
        (is (= (.getPath root) (:project-dir res))))
      (finally (delete-tree! root)))))

(deftest parent-traversal-out-of-root-is-refused
  (let [root (temp-root)]
    (try
      (let [res (ps/normalize-file-under-root root "../escaped.clj")]
        (is (r/err? res))
        (is (= :patch/outside-scope (:error res))))
      (finally (delete-tree! root)))))

;; =============================================================================
;; C5/C6 — qn-addressed ops carry no :file
;; =============================================================================

(deftest qn-only-op-passes-through-when-file-not-required
  (let [root (temp-root)]
    (try
      (let [op  {:adt/variant :patch/replace-form :qn "a.b/c" :new-body "(def c 1)"}
            res (ps/normalize-atomic-op root op false)]
        (is (r/ok? res))
        (is (= op (:ok res))))
      (finally (delete-tree! root)))))

(deftest qn-only-op-is-refused-when-file-required
  (let [root (temp-root)]
    (try
      (let [op  {:adt/variant :patch/replace-form :qn "a.b/c" :new-body "(def c 1)"}
            res (ps/normalize-atomic-op root op true)]
        (is (r/err? res))
        (is (= :patch/file-missing (:error res))))
      (finally (delete-tree! root)))))

;; =============================================================================
;; C7 — the regression: apply-patch! refuses an escaping create before effect
;; =============================================================================

(deftest apply-patch-refuses-escaping-create-before-touching-disk
  (testing "a create aimed outside the scope root never reaches the filesystem"
    (let [root    (temp-root)
          outside (io/file (.getParentFile root)
                           (str (.getName root) "-stray.clj"))]
      (try
        (let [p   (patch/carto-patch :patch/create-file
                                     {:file (.getPath outside)
                                      :ns-form "(ns stray)\n"})
              res (patch-apply/apply-patch! p {:scope (.getPath root)})]
          (is (r/err? res))
          (is (= :patch/outside-scope (:error res)))
          (is (not (.exists outside))
              "the escaping file must never have been created"))
        (finally
          (delete-tree! root)
          (.delete outside))))))

(deftest apply-patch-allows-create-inside-root
  (testing "the same create, aimed inside the scope root, still applies"
    (let [root   (temp-root)
          target (io/file root "src/inside.clj")]
      (try
        (let [p   (patch/carto-patch :patch/create-file
                                     {:file (.getPath target)
                                      :ns-form "(ns inside)\n"})
              res (patch-apply/apply-patch! p {:scope (.getPath root)})]
          (is (r/ok? res) (str "expected ok, got " (pr-str res)))
          (is (.isFile target)))
        (finally (delete-tree! root))))))
