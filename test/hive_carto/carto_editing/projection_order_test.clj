;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.projection-order-test
  "Per-file ordering of KG re-projections (review round 3, finding 1): two
   writes to one file whose re-projections overlap. The older pass is held
   by a latch after it read the older bytes; the newer write lands and
   re-projects; the older pass is released last.

   The KG is a recording scan port bound through `commit/*scan-files!*`: it
   stores, per file, the bytes it read. After both settle the KG must hold
   the disk's bytes, and the pass that projected superseded bytes must
   neither clear its commit's owed marker nor answer indexed."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-test.isolation :as iso]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.carto-editing.file-guard :as fg]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.cartography.handlers.raw-splice :as raw-splice]
            [hive-carto.cartography.test-support.carto-isolation]
            [hive-carto.cartography.test-support.post-write :as pw]
            [hive-carto.cartography.test-support.raw-splice-source :as src]
            [clojure.string :as str]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-carto.carto-editing.events :as events]
            [hive-carto.carto-editing.projection-lock :as plock]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]))

(use-fixtures
  :each
  (iso/with-isolations :carto)
  pw/with-post-write-store)

(def ^:private b-state "(ns broken)\n(defn x [] [1 2 3])\n")

(def ^:private splice-b
  "Turns `src/repaired` into `b-state`."
  {:start-line 2 :start-col 15 :end-line 2 :end-col 16 :new-text "2 3"})

(defn- owed-ids []
  (set (map :commit/id (store/commits-owing-reprojection))))

(defn- latched-scan
  "A scan port that records the bytes it read per file into KG and, when it
   read HOLD-ON, signals ENTERED and waits for RELEASE first."
  [kg hold-on entered release]
  (fn [{:keys [files]}]
    (doseq [f files]
      (let [content (slurp f)]
        (when (= hold-on content)
          (deliver entered true)
          (deref release 10000 nil))
        (swap! kg assoc (fg/canonical-path f) content)))
    {:snippets (count files) :edges 0 :errors []}))

(defn- settled-outcomes
  "The ReindexOutcome every pass the test submitted settled with."
  []
  (pw/await-passes!)
  (mapv #(deref % 10000 nil) @post-write/*post-write-tasks*))

(deftest overlapping-raw-splice-passes-leave-the-kg-on-the-newest-bytes
  ;; Fails on 60b88d7: the passes were unordered, A's re-projection landed
  ;; last ({:kg A-state :disk B-state}) and both markers cleared.
  (let [{:keys [file] :as source} (src/source-in-own-dir)
        kg      (atom {})
        entered (promise)
        release (promise)]
    (try
      (binding [post-write/*reindex-timeout-ms* 100
                post-write/*reproject-kg!*      #'commit/refresh-carto-kg!
                commit/*scan-files!*            (latched-scan kg src/repaired entered release)]
        (let [a (future (src/payload (src/splice! file)))]
          (is (true? (deref entered 10000 false)) "pass A read A-state and is held")
          (let [b (src/payload (raw-splice/handle-raw-splice
                                (merge {:file file :scope "raw-splice-test" :apply? true}
                                       splice-b)))]
            (is (true? (:applied? b)))
            (is (= b-state (slurp file)))
            (deliver release true)
            (let [a        (deref a 10000 nil)
                  outcomes (settled-outcomes)]
              (testing "the KG holds the bytes on disk"
                (is (= {(fg/canonical-path file) b-state} @kg)))
              (testing "the pass that projected superseded bytes cleared nothing itself;
                        the newest pass, which projected the bytes on disk, settled
                        both commits (CWF-1: a superseded pass hands its commits over)"
                (is (= #{} (owed-ids)))
                (is (false? (:reindexed? a)))
                (is (= [:error :indexed] (mapv :reindex outcomes)))
                (is (str/includes? (str (:reason (first outcomes))) "superseded")))
              (testing "reconcile converges the owed commit onto disk"
                (commit/reconcile-unreprojected-commits!)
                (is (= #{} (owed-ids)))
                (is (= {(fg/canonical-path file) b-state} @kg)))))))
      (finally (deliver release true) (src/discard! source)))))

(deftest a-synchronous-commit-waits-for-an-overlapping-raw-splice-pass
  ;; The synchronous path (append-action-commit! re-projecting inline) is
  ;; ordered against raw-splice's async pass by the same projection lock.
  ;; Fails on 60b88d7 for the same reason as above.
  (let [{:keys [file] :as source} (src/source-in-own-dir)
        kg      (atom {})
        entered (promise)
        release (promise)]
    (try
      (binding [post-write/*reindex-timeout-ms* 100
                post-write/*reproject-kg!*      #'commit/refresh-carto-kg!
                commit/*scan-files!*            (latched-scan kg src/repaired entered release)]
        (let [a (future (src/payload (src/splice! file)))]
          (is (true? (deref entered 10000 false)))
          (let [before (slurp file)
                _      (fg/guarded-write! file b-state)
                sync-b (future (commit/record-snapshot-action!
                                {:action/verb :raw-splice :file file}
                                {file before} [file] {:scope "raw-splice-test"}))]
            (is (= ::waiting (deref sync-b 300 ::waiting))
                "the synchronous re-projection waits for the held pass")
            (deliver release true)
            (let [b-id (get-in (deref sync-b 10000 nil) [:ok :commit-id])
                  a    (deref a 10000 nil)]
              (settled-outcomes)
              (is (= {(fg/canonical-path file) b-state} @kg))
              (is (contains? (owed-ids) (:commit-id a)))
              (is (not (contains? (owed-ids) b-id)))))))
      (finally (deliver release true) (src/discard! source)))))

(deftest a-write-form-reprojection-waits-for-an-overlapping-raw-splice-pass
  ;; The write-form path: its write goes through the :file/write handler
  ;; under the file lock, and its re-projection is the :carto/snippet-stale
  ;; handler `supersede-snippets!` (and :carto/edges-dirty), which runs
  ;; after the write and never went through refresh-carto-kg!. Fails on
  ;; 60b88d7 and on 2a40de6: the snippet re-projection took no projection
  ;; lock, so it ran while the raw-splice pass was still projecting A-state.
  (let [{:keys [file] :as source} (src/source-in-own-dir)
        kg      (atom {})
        entered (promise)
        release (promise)]
    (try
      (binding [post-write/*reindex-timeout-ms* 100
                post-write/*reproject-kg!*      #'commit/refresh-carto-kg!
                commit/*scan-files!*            (latched-scan kg src/repaired entered release)]
        (let [a (future (src/payload (src/splice! file)))]
          (is (true? (deref entered 10000 false)) "pass A read A-state and is held")
          (let [fx       (events/handle-file-write
                          {} [:file/write {:path file :content b-state
                                           :expected-hash (fg/file-hash file)}])
                _        (is (nil? (:carto-conflict fx)) "write-form's write lands")
                snippets (future (propagation/supersede-snippets!
                                  {:file file :changed-forms ["broken/x"]
                                   :deleted-forms [] :project-id "raw-splice-test"}))]
            (is (= b-state (slurp file)))
            (is (= ::waiting (deref snippets 300 ::waiting))
                "write-form's re-projection waits for the held pass")
            (deliver release true)
            (let [a        (deref a 10000 nil)
                  outcomes (settled-outcomes)]
              (is (= {:file file :forms 1}
                     (select-keys (deref snippets 10000 nil) [:file :forms]))
                  "write-form's re-projection ran once the pass was done")
              (testing "the pass that projected superseded bytes cleared nothing"
                (is (contains? (owed-ids) (:commit-id a)))
                (is (false? (:reindexed? a)))
                (is (= [:error] (mapv :reindex outcomes)))
                (is (str/includes? (str (:reason (first outcomes))) "superseded")))
              (testing "reconcile converges the owed commit onto disk"
                (commit/reconcile-unreprojected-commits!)
                (is (= #{} (owed-ids)))
                (is (= {(fg/canonical-path file) b-state} @kg)))))))
      (finally (deliver release true) (src/discard! source)))))

(defn- lock-probe
  "Run (RUN! file) while another thread holds FILE's projection lock, over a
   temp source. -> {:waited? did RUN! not finish while the lock was held,
   :answered? did it finish once released}. RUN! answers a derefable."
  [run!]
  (let [{:keys [file] :as source} (src/source-in-own-dir)
        held    (promise)
        release (promise)
        holder  (future (plock/with-projection-locks* [file]
                          (fn [] (deliver held true) (deref release 10000 nil))))]
    (try
      (deref held 10000 nil)
      (let [task    (run! file)
            waited? (= ::waiting (deref task 300 ::waiting))]
        (deliver release true)
        {:waited?   waited?
         :answered? (not= ::timeout (deref task 10000 ::timeout))})
      (finally (deliver release true) (deref holder 10000 nil) (src/discard! source)))))

(defn supersede-lock-rows
  "Golden rows of `supersede-snippets!` against a held projection lock."
  []
  {:held (lock-probe (fn [file]
                       (future (propagation/supersede-snippets!
                                {:file file :changed-forms ["broken/x"]
                                 :deleted-forms [] :project-id "raw-splice-test"}))))})

(deftrifecta supersede-snippets-projection-lock propagation/supersede-snippets!
  {:golden-path "test/golden/hive-carto/supersede-snippets-projection-lock.edn"
   :golden-expr (supersede-lock-rows)
   :gen (gen/hash-map :file (gen/return "/nonexistent/projection-order.clj")
                      :changed-forms (gen/vector gen/string-alphanumeric 0 2)
                      :deleted-forms (gen/return [])
                      :project-id (gen/return "raw-splice-test"))
   :num-tests 10
   :pred (fn [answer] (and (map? answer) (contains? answer :forms)))
   :mutations [["no-projection-lock"
                (fn [{:keys [file changed-forms]}]
                  {:file (str file) :forms (count changed-forms)})]]
   :assert (fn []
             (is (= {:held {:waited? true :answered? true}} (supersede-lock-rows))))})

(defn edges-dirty-lock-rows
  "Golden rows of `handle-edges-dirty` against a held projection lock."
  []
  {:held (lock-probe (fn [file]
                       (propagation/handle-edges-dirty
                        {:file file :changed-fns ["x"] :scope "raw-splice-test"})))})

(deftrifecta edges-dirty-projection-lock propagation/handle-edges-dirty
  {:golden-path "test/golden/hive-carto/edges-dirty-projection-lock.edn"
   :golden-expr (edges-dirty-lock-rows)
   :gen (gen/hash-map :file (gen/return "/nonexistent/projection-order.clj")
                      :changed-fns (gen/vector gen/string-alphanumeric 0 2)
                      :scope (gen/return "raw-splice-test"))
   :num-tests 5
   :pred (fn [task] (instance? java.util.concurrent.Future task))
   :mutations [["no-projection-lock" (fn [_event] (future nil))]]
   :assert (fn []
             (is (= {:held {:waited? true :answered? true}} (edges-dirty-lock-rows))))})

(defn index-now-lock-rows
  "Golden rows of `index-file-now!` against a held projection lock: it waits
   for the holder, and a lock it cannot get in time answers :ok? false."
  []
  {:held      (lock-probe (fn [file]
                            (future (propagation/index-file-now!
                                     {:file file :scope "raw-splice-test"}))))
   :timed-out (let [{:keys [file] :as source} (src/source-in-own-dir)
                    held    (promise)
                    release (promise)
                    holder  (future (plock/with-projection-locks* [file]
                                      (fn [] (deliver held true) (deref release 10000 nil))))]
                (try
                  (deref held 10000 nil)
                  (let [answer (binding [plock/*lock-timeout-ms* 50]
                                 (propagation/index-file-now! {:file file :scope "raw-splice-test"}))]
                    {:ok?     (:ok? answer)
                     :locked? (str/includes? (str (:error answer)) "projection lock")})
                  (finally (deliver release true) (deref holder 10000 nil) (src/discard! source))))})

(deftrifecta index-file-now-projection-lock propagation/index-file-now!
  {:golden-path "test/golden/hive-carto/index-file-now-projection-lock.edn"
   :golden-expr (index-now-lock-rows)
   :gen (gen/hash-map :file (gen/return "/nonexistent/projection-order.clj")
                      :scope (gen/return "raw-splice-test"))
   :num-tests 5
   :pred (fn [answer] (and (map? answer) (contains? answer :ok?)))
   :mutations [["no-projection-lock"
                (fn [{:keys [file]}] {:ok? true :mode :single-file :file (str file)
                                      :forms-indexed 0 :forms-attempted 0})]]
   :assert (fn []
             (is (= {:held      {:waited? true :answered? true}
                     :timed-out {:ok? false :locked? true}}
                    (index-now-lock-rows))))})
