;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.action-algebra.undo-conflict-test
  "A snapshot undo restores a file only while it still holds what the commit
   wrote: an edit that landed after the commit is never erased."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.undo :as undo]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.patch :as patch]
            [hive-carto.carto-editing.patch-apply :as papply]))

(use-fixtures :each
  (fn [t]
    (store/reset-for-test!)
    (store/set-db-path! (store/make-mem-config (str (java.util.UUID/randomUUID))))
    (store/ensure-conn!)
    (try (t) (finally (store/reset-for-test!)))))

(defn- tmp-file
  [content]
  (let [dir (java.io.File. (System/getProperty "java.io.tmpdir")
                           (str "undo-conflict-" (java.util.UUID/randomUUID)))]
    (.mkdirs dir)
    (let [f (java.io.File. dir "foo.clj")]
      (spit f content)
      (.getCanonicalPath f))))

(defn- rf
  [qn file body]
  (patch/carto-patch :patch/replace-form {:qn qn :file file :new-body body}))

(defn- snapshot-only-verdict
  "A verdict with no inverse patch, so undo falls through to the snapshot."
  [fwd qn]
  {:patch fwd :inverse nil :law {:ok? true}
   :action {:adt/type :Action :adt/variant :action/make-pure :qn qn}
   :conformal-delta {}})

(def ^:private original
  "(ns foo)\n\n(defn g [] 1)\n\n(defn h [] 1)\n")

(deftest post-images-round-trip-through-the-store
  (let [post {"/tmp/a.clj" "abc" "/tmp/gone.clj" nil}]
    (store/append-commit! (alog/make-commit {:id "pi" :timestamp #inst "2026-09-14"
                                             :post-images post}))
    (store/append-commit! (alog/make-commit {:id "legacy" :timestamp #inst "2026-09-14"}))
    (is (= post (:commit/post-images (store/load-commit "pi"))))
    (is (nil? (:commit/post-images (store/load-commit "legacy")))
        "no recorded post-images decode as unknown")))

(deftest snapshot-undo-refuses-to-erase-a-later-edit
  (let [path (tmp-file original)
        ctx  {:file-of {"foo/g" path}}
        cres (commit/commit! (snapshot-only-verdict (rf "foo/g" path "(defn g [] 2)") "foo/g") ctx)]
    (is (r/ok? cres))
    (is (= {path (fg/file-hash path)}
           (:commit/post-images (store/load-commit (:commit-id (:ok cres)))))
        "the commit persisted what its apply left on disk")
    (testing "another agent edits the same file after the commit"
      (let [later (papply/apply-patch! (rf "foo/h" path "(defn h [] :other-agent)") {})]
        (is (r/ok? later))))
    (let [ures (undo/undo ctx)
          src  (slurp path)]
      (is (= :undo-failed (:error ures)))
      (is (= [path] (map :file (:rollback-conflicts ures))))
      (is (str/includes? src "(defn h [] :other-agent)") "the later edit survives")
      (is (str/includes? src "(defn g [] 2)") "nothing was half-restored"))))

(deftest snapshot-undo-restores-when-nothing-changed-since
  (let [path (tmp-file original)
        ctx  {:file-of {"foo/g" path}}
        cres (commit/commit! (snapshot-only-verdict (rf "foo/g" path "(defn g [] 2)") "foo/g") ctx)
        ures (undo/undo ctx)]
    (is (r/ok? cres))
    (is (r/ok? ures))
    (is (= :snapshot (:via (:ok ures))))
    (is (= original (slurp path)))))
