;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.post-write-elastic-test
  "CWF-1 acceptance: text writes answer after the index leg, the KG leg
   settles the commit on its own, :wait-kg? waits, passes for one file
   coalesce, passes for many files run concurrently while the KG writer gate
   never admits more than its permits. Ports are bindings; nothing is
   redefined."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-test.isolation :as iso]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.carto-editing.post-write-exec :as exec]
            [hive-carto.cartography.handlers.find-replace :as find-replace]
            [hive-carto.cartography.test-support.carto-isolation]
            [hive-carto.cartography.test-support.post-write :as pw]
            [hive-carto.cartography.test-support.raw-splice-source :as src]))

(use-fixtures :each
  (iso/with-isolations :carto)
  pw/with-post-write-store
  (fn [t] (binding [post-write/*wait-kg?* false
                    exec/*sizes* {:debounce-ms 0 :group-ms 0}]
            (t))))

(defn- owed-ids []
  (set (map :commit/id (store/commits-owing-reprojection))))

(defn- eventually
  "Poll PRED every 20 ms for up to MS. -> its last value."
  [ms pred]
  (loop [left ms]
    (or (pred) (if (pos? left) (do (Thread/sleep 20) (recur (- left 20))) (pred)))))

(defn- slow-kg
  "A KG port that blocks on RELEASE and counts its calls in CALLS."
  [release calls]
  (fn [files scope]
    (swap! calls conj [files scope])
    @release
    (pw/reprojection-stub files scope)))

(deftest raw-splice-answers-before-the-kg-leg-finishes
  (let [{:keys [file] :as source} (src/source-in-own-dir)
        release (promise)
        calls   (atom [])]
    (try
      (binding [post-write/*reproject-kg!* (slow-kg release calls)]
        (let [t0     (System/nanoTime)
              data   (src/payload (src/splice! file))
              ms     (/ (- (System/nanoTime) t0) 1e6)
              cid    (:commit-id data)]
          (testing "answered with the write landed and the KG pending, not an error"
            (is (true? (:ok? data)))
            (is (true? (:kg-pending data)))
            (is (nil? (:reindex-error data)))
            (is (< ms 5000) "the caller did not wait for the held KG leg"))
          (testing "the owed marker is persisted while the KG leg runs"
            (is (contains? (owed-ids) cid)))
          (deliver release true)
          (pw/await-passes!)
          (testing "the KG leg settles the commit on its own"
            (is (not (contains? (owed-ids) cid)))
            (is (= :indexed (get-in (first (post-write/recent-settled cid)) [:outcome :reindex]))))))
      (finally (deliver release true) (src/discard! source)))))

(deftest find-replace-answers-before-the-kg-leg-finishes
  (let [{:keys [file] :as source} (src/source-in-own-dir)
        release (promise)]
    (try
      (binding [post-write/*reproject-kg!* (slow-kg release (atom []))]
        (let [data (src/payload (find-replace/handle-find-replace
                                 {:file file :scope "raw-splice-test" :apply? true
                                  :find "[1 2)" :replace "[1 2])"}))]
          (is (true? (:ok? data)))
          (is (true? (:kg-pending data)))
          (is (contains? (owed-ids) (:commit-id data)))))
      (finally (deliver release true) (pw/await-passes!) (src/discard! source)))))

(deftest a-deferred-leg-left-owed-is-settled-by-reconcile
  (let [{:keys [file] :as source} (src/source-in-own-dir)]
    (try
      (let [data (binding [post-write/*reproject-kg!* (fn [_ _] {:errors ["kg down"]})]
                   (let [d (src/payload (src/splice! file))] (pw/await-passes!) d))
            cid  (:commit-id data)]
        (is (true? (:ok? data)) "the write is ok whatever the KG leg did")
        (is (contains? (owed-ids) cid) "the failed KG leg left the commit owed")
        (binding [commit/*scan-files!* (fn [_] {:snippets 1 :edges 0 :errors []})]
          (commit/reconcile-unreprojected-commits!))
        (is (not (contains? (owed-ids) cid)) "reconcile settled it"))
      (finally (src/discard! source)))))

(deftest wait-kg-waits-for-the-whole-pass
  (let [file    "/tmp/post-write-elastic-wait.clj"
        release (promise)
        done    (future (binding [post-write/*reproject-kg!* (slow-kg release (atom []))]
                          (post-write/await-pass! {:file file :scope "s" :wait-kg? true})))]
    (is (= ::waiting (deref done 300 ::waiting)) "still waiting on the held KG leg")
    (deliver release true)
    (is (= :indexed (:reindex (deref done 10000 nil))))))

(deftest five-passes-for-one-file-project-once
  (let [file    "/tmp/post-write-elastic-coalesce.clj"
        release (promise)
        kg      (atom 0)
        commits (mapv (fn [i]
                        (get-in (commit/record-snapshot-action!
                                 {:action/verb :raw-splice :file file}
                                 {file (str "(ns v" i ")")} [file]
                                 {:scope "s" :defer-reprojection? true})
                                [:ok :commit-id]))
                      (range 5))]
    (binding [exec/*sizes*               {:debounce-ms 200 :group-ms 0}
              post-write/*reindex-file!* (fn [e] @release (pw/index-stub e))
              post-write/*reproject-kg!* (fn [fs s] (swap! kg inc) (pw/reprojection-stub fs s))
              post-write/*reindex-timeout-ms* 1]
      (doseq [c commits]
        (post-write/await-pass! {:file file :scope "s" :commit-id c}))
      (deliver release true)
      (pw/await-passes!))
    (is (= 1 @kg) "one KG projection for the burst")
    (is (empty? (filter (set commits) (owed-ids))) "the newest pass settled every commit")))

(defn- recording-gate
  "A :kg gate map whose KG port records the peak concurrency it saw."
  [permits]
  (exec/make-gates {:kg-permits permits :journal-permits 1 :index-permits 32
                    :gate-timeout-ms 20000}))

(deftest twenty-files-run-concurrently-under-the-kg-gate
  (let [files   (mapv #(str "/tmp/post-write-elastic-" % ".clj") (range 20))
        in-kg   (atom 0) peak-kg (atom 0)
        in-idx  (atom 0) peak-idx (atom 0)
        track   (fn [cur peak] (let [n (swap! cur inc)] (swap! peak max n)))]
    (binding [exec/*gates*               (recording-gate 1)
              exec/*sizes*               {:debounce-ms 0 :group-ms 5}
              post-write/*reindex-file!* (fn [e] (track in-idx peak-idx)
                                           (Thread/sleep 100) (swap! in-idx dec)
                                           (pw/index-stub e))
              post-write/*reproject-kg!* (fn [fs s] (track in-kg peak-kg)
                                           (Thread/sleep 20) (swap! in-kg dec)
                                           (pw/reprojection-stub fs s))]
      (let [t0 (System/nanoTime)
            answers (doall (pmap #(post-write/await-pass! {:file % :scope "s"}) files))
            ms (/ (- (System/nanoTime) t0) 1e6)]
        (pw/await-passes!)
        (is (every? #(= :deferred (:reindex %)) answers))
        (is (> @peak-idx 1) "index legs of different files overlapped")
        (is (< ms 1500) "20 index legs of 100 ms did not run one after another")
        (is (= 1 @peak-kg) "the KG writer gate never admitted more than one")))))
