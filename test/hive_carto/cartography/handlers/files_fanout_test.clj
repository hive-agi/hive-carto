;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.files-fanout-test
  "`files` on raw-splice and find-replace (CARTO-BATCH-WRITE P2): one call
   edits N files as ONE text transaction, so one ActionCommit, one undo and
   one index pass; every file is planned first and one bad file means zero
   writes; a glob expands under the scope root; `file` with `files` is
   refused.

   The store is a fresh in-memory one per test; the post-write ports are
   bound (never redefined) to recording stubs."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.undo :as undo]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.cartography.handlers.files-fanout :as ff]
            [hive-carto.cartography.test-support.post-write :as pw]
            [hive-carto.cartography.write-scope :as write-scope]))

(use-fixtures :each pw/with-post-write-store)

(def ^:private header
  ";; SPDX-License-Identifier: GPL-3.0-or-later\n;; Copyright (C) 2026 buddhilw\n\n")

(defn- source-of [i]
  (str "(ns demo.f" i ")\n\n(defn f" i " [x] (+ x " i "))\n"))

(defn fixture-dir
  "A temp dir holding N three-line .clj files under src/, plus one README.md.
   -> {:dir path :files [canonical path]}."
  [n]
  (let [dir   (.toFile (java.nio.file.Files/createTempDirectory
                        "files-fanout-" (make-array java.nio.file.attribute.FileAttribute 0)))
        src   (doto (io/file dir "src") .mkdirs)
        files (mapv (fn [i]
                      (let [f (io/file src (str "f" i ".clj"))]
                        (spit f (source-of i))
                        (.getCanonicalPath f)))
                    (range n))]
    (spit (io/file dir "README.md") "# demo\n")
    {:dir (.getCanonicalPath dir) :files files}))

(defn discard! [{:keys [dir]}]
  (doseq [f (reverse (file-seq (io/file dir)))] (.delete ^java.io.File f)))

(defn- decode [result]
  (json/read-str (:text result) :key-fn keyword))

(defn header-params
  "raw-splice params prepending `header` at 1:1 of every file of FILES."
  [dir files]
  {:scope dir :files files :start-line 1 :start-col 1 :end-line 1 :end-col 1
   :new-text header})

(defn- commit-count [] (count (store/load-log)))

(deftest a-files-preview-writes-nothing-and-reports-every-file
  (let [{:keys [dir files] :as fx} (fixture-dir 3)
        originals (mapv slurp files)]
    (try
      (let [before (commit-count)
            answer (decode (ff/handle-raw-splice (header-params dir files)))]
        (is (true? (:ok? answer)) (pr-str answer))
        (is (true? (:preview? answer)))
        (is (false? (:applied? answer)))
        (is (= "raw-splice" (:command answer)))
        (is (= {:files 3 :files-changed 3 :applied? false :refused 0} (:summary answer)))
        (is (= files (mapv :file (:files answer))))
        (is (every? #(str/includes? (:diff %) "SPDX") (:files answer)))
        (is (= originals (mapv slurp files)))
        (is (= before (commit-count))))
      (finally (discard! fx)))))

(deftest six-files-are-one-commit-one-index-pass-and-one-undo
  (let [{:keys [dir files] :as fx} (fixture-dir 6)
        originals   (mapv slurp files)
        reprojected (atom [])
        indexed     (atom [])]
    (try
      (binding [post-write/*reproject-kg!* (fn [fs scope]
                                             (swap! reprojected conj (vec fs))
                                             (pw/reprojection-stub fs scope))
                post-write/*reindex-file!* (fn [req]
                                             (swap! indexed conj (:file req))
                                             (pw/index-stub req))]
        (let [before (commit-count)
              answer (decode (ff/handle-raw-splice (assoc (header-params dir files) :apply? true)))]
          (testing "applied and journaled"
            (is (true? (:ok? answer)) (pr-str answer))
            (is (true? (:applied? answer)))
            (is (true? (:journaled? answer)))
            (is (= 6 (get-in answer [:summary :files-changed]))))
          (testing "every file carries the header"
            (doseq [[i f] (map-indexed vector files)]
              (is (= (str header (source-of i)) (slurp f)))))
          (testing "ONE journal entry holding all six snapshots"
            (is (= (inc before) (commit-count)))
            (let [head (store/head-commit)]
              (is (= (:commit-id answer) (:commit/id head)))
              (is (= (set files) (set (keys (:commit/snapshot head)))))))
          (testing "ONE index pass and one KG re-projection of all six"
            (is (= (set files) (set @indexed)))
            (is (= 1 (count @reprojected))))
          (testing "one undo restores every file byte-exactly"
            (let [res (undo/undo {:scope dir})]
              (is (contains? res :ok) (pr-str res))
              (is (= (:commit-id answer) (get-in res [:ok :undone]))))
            (is (= originals (mapv slurp files))))))
      (finally (discard! fx)))))

(deftest one-bad-file-refuses-the-whole-call-and-writes-nothing
  (let [{:keys [dir files] :as fx} (fixture-dir 4)
        bad-a     (nth files 1)
        bad-b     (nth files 3)
        _         (spit bad-a (str "(def twice 1)\n" (slurp bad-a) "(def twice 2)\n"))
        _         (spit bad-b "(ns demo.none)\n")
        originals (mapv slurp files)]
    (try
      (let [before (commit-count)
            answer (decode (ff/handle-find-replace
                            {:scope dir :files files :find "(def" :replace "(def ^:x"
                             :expect 1 :apply? true}))]
        (testing "refused, naming EVERY failing file"
          (is (false? (:ok? answer)) (pr-str answer))
          (is (false? (:applied? answer)))
          (is (= #{bad-a bad-b} (set (:failed-files answer))))
          (is (= 2 (get-in answer [:summary :refused])))
          (is (str/includes? (:message answer) bad-a))
          (is (str/includes? (:message answer) bad-b)))
        (testing "zero writes and zero journal entries"
          (is (= originals (mapv slurp files)))
          (is (= before (commit-count)))))
      (finally (discard! fx)))))

(deftest a-range-out-of-bounds-in-one-file-writes-nothing
  (let [{:keys [dir files] :as fx} (fixture-dir 3)
        short-f   (nth files 2)
        _         (spit short-f "(ns demo.short)\n")
        originals (mapv slurp files)]
    (try
      (let [answer (decode (ff/handle-raw-splice
                            {:scope dir :files files :start-line 3 :start-col 1
                             :end-line 3 :end-col 2 :new-text "X" :apply? true}))]
        (is (false? (:ok? answer)) (pr-str answer))
        (is (= [short-f] (:failed-files answer)))
        (is (= originals (mapv slurp files))))
      (finally (discard! fx)))))

(deftest a-glob-expands-under-the-scope-root
  (let [{:keys [dir files] :as fx} (fixture-dir 3)]
    (try
      (testing "relative glob, scope root"
        (is (= {:ok files} (ff/expand-files "src/*.clj" dir))))
      (testing "absolute glob; the README is not matched"
        (is (= {:ok files} (ff/expand-files (str dir "/**.clj") nil))))
      (testing "a glob matching nothing is refused"
        (is (= :files/no-match (:error (ff/expand-files "src/*.go" dir)))))
      (testing "a glob call applies to every match"
        (let [answer (decode (ff/handle-find-replace
                              {:scope dir :files "src/*.clj" :find "(defn" :replace "(defn-"
                               :apply? true}))]
          (is (true? (:ok? answer)) (pr-str answer))
          (is (= 3 (get-in answer [:summary :files-changed])))
          (is (every? #(str/includes? (slurp %) "(defn- ") files))))
      (finally (discard! fx)))))

(deftest file-and-files-together-are-refused
  (let [{:keys [dir files] :as fx} (fixture-dir 2)
        originals (mapv slurp files)]
    (try
      (doseq [answer [(decode (ff/handle-raw-splice
                               (assoc (header-params dir files) :file (first files) :apply? true)))
                      (decode (ff/handle-find-replace
                               {:scope dir :file (first files) :files files
                                :find "(defn" :replace "(defn-" :apply? true}))]]
        (is (false? (:ok? answer)))
        (is (re-find #"`file` OR `files`" (:error answer))))
      (is (= originals (mapv slurp files)))
      (finally (discard! fx)))))

(deftest a-call-without-files-is-the-single-file-handler
  (let [{:keys [dir files] :as fx} (fixture-dir 1)]
    (try
      (let [answer (decode (ff/handle-find-replace
                            {:scope dir :file (first files) :find "(defn" :replace "(defn-"}))]
        (is (true? (:ok? answer)) (pr-str answer))
        (is (nil? (:mode answer)))
        (is (= "find-replace" (:command answer))))
      (finally (discard! fx)))))

(deftest the-files-param-names-the-write-scope
  (let [root-of (fn [f] (when (str/starts-with? f "/repo/") "/repo"))]
    (is (= "/repo" (:scope (write-scope/with-file-scope root-of {:files ["/repo/src/a.clj"]}))))
    (is (= "/repo" (:scope (write-scope/with-file-scope root-of {:files "/repo/src/**/*.clj"}))))
    (is (nil? (:scope (write-scope/with-file-scope root-of {:files ["src/a.clj"]}))))))
