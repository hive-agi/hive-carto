;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.refactor-tx-text-test
  "refactor-tx text ops (CARTO-BATCH-WRITE P3): N text edits across N files
   are ONE journaled ActionCommit, one action_undo restores every file
   byte-exactly, a failure while planning writes nothing, and ops on one file
   compose over the in-memory overlay.

   The store is a fresh in-memory one per test; the post-write ports are
   bound (never redefined) to recording stubs."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.undo :as undo]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.cartography.handlers.refactor-tx :as rtx]
            [hive-carto.cartography.handlers.text-tx :as text-tx]
            [hive-carto.cartography.test-support.post-write :as pw]))

(use-fixtures :each pw/with-post-write-store)

(def ^:private header ";; SPDX-License-Identifier: EPL-2.0\n;; Copyright 2026 hive\n")

(defn- source-of [i]
  (str "(ns demo.f" i ")\n\n(defn f" i " [x] (+ x " i "))\n"))

(defn- fixture-dir
  "A temp dir holding N .clj files. -> {:dir path :files [canonical path]}."
  [n]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "text-tx-" (make-array java.nio.file.attribute.FileAttribute 0)))
        files (mapv (fn [i]
                      (let [f (io/file dir (str "f" i ".clj"))]
                        (spit f (source-of i))
                        (.getCanonicalPath f)))
                    (range n))]
    {:dir (.getCanonicalPath dir) :files files}))

(defn- discard! [{:keys [dir]}]
  (doseq [f (reverse (file-seq (io/file dir)))] (.delete ^java.io.File f)))

(defn- decode [result]
  (json/read-str (:text result) :key-fn keyword))

(defn- header-ops [files]
  (mapv (fn [f] {:op :raw-splice :file f :start-line 1 :start-col 1
                 :end-line 1 :end-col 1 :new-text header})
        files))

(defn- run-tx [dir ops]
  (decode (rtx/handle-refactor-tx {:scope dir :ops ops})))

(defn- commit-count [] (count (store/load-log)))

(deftest six-header-prepends-are-one-journaled-commit
  (let [{:keys [dir files] :as fx} (fixture-dir 6)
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
              answer (run-tx dir (header-ops files))]
          (testing "the transaction landed and was journaled"
            (is (true? (:ok? answer)) (pr-str answer))
            (is (true? (:journaled? answer)))
            (is (= 6 (:ops-executed answer)))
            (is (= (set files) (set (:files-changed answer)))))
          (testing "every file carries the header"
            (doseq [[i f] (map-indexed vector files)]
              (is (= (str header (source-of i)) (slurp f)))))
          (testing "ONE commit, holding all six snapshots"
            (is (= (inc before) (commit-count)))
            (let [head (store/head-commit)]
              (is (= (:commit-id answer) (:commit/id head)))
              (is (= (set files) (set (keys (:commit/snapshot head)))))))
          (testing "ONE index pass: every file indexed, one KG re-projection of all six"
            (is (= "indexed" (get-in answer [:index :reindex])))
            (is (= (set files) (set @indexed)))
            (is (= 1 (count @reprojected)))
            (is (= (set files) (set (first @reprojected)))))
          (testing "the answer reports its stages"
            (is (every? #(contains? (:stages answer) %)
                        [:plan :verdict :write :journal :index])))))
      (finally (discard! fx)))))

(deftest one-undo-restores-all-six-files-byte-exactly
  (let [{:keys [dir files] :as fx} (fixture-dir 6)
        originals (mapv slurp files)]
    (try
      (let [answer (run-tx dir (header-ops files))]
        (is (true? (:ok? answer)) (pr-str answer))
        (is (not= originals (mapv slurp files)))
        (let [res (undo/undo {:scope dir})]
          (is (contains? res :ok) (pr-str res))
          (is (= (:commit-id answer) (get-in res [:ok :undone]))))
        (is (= originals (mapv slurp files))))
      (finally (discard! fx)))))

(deftest a-failure-mid-plan-writes-nothing
  (let [{:keys [dir files] :as fx} (fixture-dir 6)
        originals (mapv slurp files)
        ops       (assoc (header-ops files) 3
                         {:op :find-replace :file (nth files 3)
                          :find "(defn f3" :replace "(defn g3" :expect 2})]
    (try
      (let [before (commit-count)
            answer (run-tx dir ops)]
        (is (false? (:ok? answer)))
        (is (false? (:applied? answer)))
        (is (= 3 (:failed-op answer)))
        (is (= "text-tx/plan-failed" (:error answer)))
        (testing "no file was written and nothing was journaled"
          (is (= originals (mapv slurp files)))
          (is (= before (commit-count)))))
      (finally (discard! fx)))))

(deftest two-ops-on-one-file-compose-over-the-overlay
  (let [{:keys [dir files] :as fx} (fixture-dir 1)
        f (first files)]
    (try
      (let [answer (run-tx dir [{:op :raw-splice :file f :start-line 1 :start-col 1
                                 :end-line 1 :end-col 1 :new-text header}
                                ;; This text exists only in the bytes op 0 left.
                                {:op "find-replace" :file f
                                 :find "EPL-2.0" :replace "MPL-2.0"}])]
        (is (true? (:ok? answer)) (pr-str answer))
        (is (= (str (str/replace header "EPL-2.0" "MPL-2.0") (source-of 0))
               (slurp f)))
        (is (= [f] (:files-changed answer)))
        (is (= {(keyword f) 1} (:hunks answer))))
      (finally (discard! fx)))))

(deftest coll-insert-plans-on-the-bytes-a-splice-left
  (let [{:keys [dir files] :as fx} (fixture-dir 1)
        f (first files)]
    (try
      (let [answer (run-tx dir [{:op :raw-splice :file f :start-line 2 :start-col 1
                                 :end-line 2 :end-col 1 :new-text "(def xs [1 2])\n"}
                                {:op :coll-insert :file f :name "xs" :element "3"}])]
        (is (true? (:ok? answer)) (pr-str answer))
        (is (= "(ns demo.f0)\n(def xs [1 2 3])\n\n(defn f0 [x] (+ x 0))\n" (slurp f))))
      (finally (discard! fx)))))

(deftest text-and-structural-ops-do-not-mix
  (let [{:keys [dir files] :as fx} (fixture-dir 1)]
    (try
      (let [answer (decode (rtx/handle-refactor-tx
                            {:scope dir
                             :ops [(first (header-ops files))
                                   {:op :insert-form :file (first files) :body "(def z 1)"}]}))]
        (is (re-find #"split them from the structural ops" (str (:error answer))))
        (is (= (source-of 0) (slurp (first files)))))
      (finally (discard! fx)))))

;; -----------------------------------------------------------------------------
;; Guards: drift, verdict, post-images, both rollback paths
;; -----------------------------------------------------------------------------

(deftest a-file-that-drifted-since-planning-is-refused-and-left-alone
  (let [{:keys [files] :as fx} (fixture-dir 2)
        [f0 f1] files
        write-all! @#'text-tx/write-all!]
    (try
      (spit f0 "foreign")
      (let [res (write-all! (sorted-map f0 {:base (source-of 0) :current "mine-0"}
                                        f1 {:base (source-of 1) :current "mine-1"}))]
        (is (= :patch/conflict (:error res)))
        (is (= [f0] (map :file (:conflicts res))))
        (testing "nothing was written, the foreign bytes stay"
          (is (= "foreign" (slurp f0)))
          (is (= (source-of 1) (slurp f1)))))
      (finally (discard! fx)))))

(deftest a-tier-rejected-plan-writes-nothing
  (let [{:keys [dir files] :as fx} (fixture-dir 2)
        before (commit-count)]
    (try
      (let [answer (run-tx dir [(first (header-ops files))
                                {:op :raw-splice :file (second files) :start-line 1 :start-col 1
                                 :end-line 1 :end-col 1 :new-text "("}])]
        (is (false? (:ok? answer)))
        (is (false? (:applied? answer)))
        (is (= "text-tx/post-plan-invalid" (:error answer)))
        (is (= [(second files)] (map :file (:invalid answer))))
        (is (= [(source-of 0) (source-of 1)] (mapv slurp files)))
        (is (= before (commit-count))))
      (finally (discard! fx)))))

(deftest the-commit-records-every-file-post-image
  (let [{:keys [dir files] :as fx} (fixture-dir 3)]
    (try
      (let [answer (run-tx dir (header-ops files))]
        (is (true? (:ok? answer)) (pr-str answer))
        (is (= (into {} (map (fn [f] [(fg/canonical-path f) (fg/file-hash f)])) files)
               (:commit/post-images (store/head-commit)))))
      (finally (discard! fx)))))

(defn- failing-third-write
  "A write port that writes the first two files and throws on the third,
   calling (BEFORE-THROW) first."
  [before-throw]
  (let [n (atom 0)]
    (fn [path content]
      (if (= 3 (swap! n inc))
        (do (before-throw) (throw (ex-info "disk full" {})))
        (fg/atomic-write! path content)))))

(deftest a-failed-write-rolls-every-file-back
  (let [{:keys [dir files] :as fx} (fixture-dir 4)
        originals (mapv slurp files)
        before    (commit-count)]
    (try
      (let [answer (binding [text-tx/*write!* (failing-third-write (constantly nil))]
                     (run-tx dir (header-ops files)))]
        (is (false? (:ok? answer)))
        (is (= "text-tx/write-failed" (:error answer)))
        (is (false? (:applied? answer)))
        (is (true? (:rollback-ok? answer)))
        (is (= originals (mapv slurp files)))
        (is (= before (commit-count))))
      (finally (discard! fx)))))

(deftest a-failed-write-whose-rollback-fails-reports-the-files-left-modified
  (let [{:keys [dir files] :as fx} (fixture-dir 4)
        f0     (first files)
        before (commit-count)]
    (try
      (let [answer (binding [text-tx/*write!* (failing-third-write #(spit f0 "foreign"))]
                     (run-tx dir (header-ops files)))]
        (is (false? (:ok? answer)))
        (is (true? (:applied? answer)))
        (is (false? (:journaled? answer)))
        (is (false? (:undo-available? answer)))
        (is (false? (:rollback-ok? answer)))
        (is (= [f0] (:files-left-modified answer)))
        (is (re-find #"left modified" (:message answer)))
        (is (= "foreign" (slurp f0)))
        (is (= (map source-of [1 2 3]) (map slurp (rest files))))
        (is (= before (commit-count))))
      (finally (discard! fx)))))

(deftest a-failed-journal-rolls-every-file-back
  (let [{:keys [dir files] :as fx} (fixture-dir 3)
        originals (mapv slurp files)
        before    (commit-count)]
    (try
      (let [answer (binding [text-tx/*journal!* (fn [& _] (throw (ex-info "store down" {})))]
                     (run-tx dir (header-ops files)))]
        (is (false? (:ok? answer)))
        (is (= "text-tx/journal-failed" (:error answer)))
        (is (false? (:applied? answer)))
        (is (true? (:rollback-ok? answer)))
        (is (= originals (mapv slurp files)))
        (is (= before (commit-count))))
      (finally (discard! fx)))))

(deftest a-failed-journal-whose-rollback-fails-reports-the-files-left-modified
  (let [{:keys [dir files] :as fx} (fixture-dir 3)
        f0 (first files)]
    (try
      (let [answer (binding [text-tx/*journal!* (fn [& _]
                                                  (spit f0 "foreign")
                                                  (throw (ex-info "store down" {})))]
                     (run-tx dir (header-ops files)))]
        (is (false? (:ok? answer)))
        (is (= "text-tx/journal-failed" (:error answer)))
        (is (true? (:applied? answer)))
        (is (false? (:journaled? answer)))
        (is (= [f0] (:files-left-modified answer)))
        (is (= "foreign" (slurp f0)))
        (is (= (map source-of [1 2]) (map slurp (rest files)))))
      (finally (discard! fx)))))

(deftest left-modified-names-failed-and-conflicting-files
  (is (= ["/a" "/b" "/c"]
         (text-tx/left-modified {:failed ["/c" "/a"]
                                 :conflicts [{:file "/b"} {:file "/a"}]}))))

(deftest text-op-recognition
  (is (text-tx/text-op? {:op :raw-splice}))
  (is (text-tx/text-op? {:op ":find-replace"}))
  (is (text-tx/text-op? {:op "coll-insert"}))
  (is (not (text-tx/text-op? {:op :write-form}))))
