;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.post-write-test
  "The post-write pass through its ports: the outcome it settles, the owed
   marker it may clear, the deadline it answers at without cancelling, and
   the saturated pool that rejects it. Ports are bindings; nothing is
   redefined."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [malli.core :as m]
            [hive-test.golden :as golden]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.action-algebra.commit :as commit]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.carto-editing.edit-outcome :as outcome]
            [hive-carto.carto-editing.edit-progress :as progress]
            [hive-carto.carto-editing.post-write :as post-write]
            [hive-carto.cartography.test-support.post-write :as pw]
            [hive-carto.cartography.admission :as admission]
            [hive-carto.carto-editing.settled-outcome :as settled-outcome]
            [hive-carto.carto-editing.post-write-exec :as exec]))

(use-fixtures :each
  pw/with-post-write-store
  ;; This suite exercises the default path: the caller answers after the
  ;; index leg and the KG leg settles the commit on its own.
  (fn [t] (binding [post-write/*wait-kg?* false] (t))))

(def ^:private real-await-pass!
  "The production pass, held so a mutant can delegate to it."
  post-write/await-pass!)

(def ^:private golden-path "test/golden/hive-carto/post-write-pass.edn")

(defn- owed-commit!
  "Journal FILE the way raw-splice does, its KG re-projection deferred.
   -> the commit id, owed."
  [file]
  (get-in (commit/record-snapshot-action! {:action/verb :raw-splice :file file}
                                          {file "(ns before)"} [file]
                                          {:scope "post-write-test"
                                           :defer-reprojection? true})
          [:ok :commit-id]))

(defn- owed? [commit-id]
  (contains? (set (map :commit/id (store/commits-owing-reprojection))) commit-id))

(defn- pass-row
  "One pass over a freshly owed commit, with the ports answering INDEX and
   REPROJECTION: the outcome the caller got and whether the commit is owed
   once the pass is done."
  [index reprojection]
  (let [file      "/tmp/post-write-test.clj"
        commit-id (owed-commit! file)]
    (binding [post-write/*reindex-file!* (constantly index)
              post-write/*reproject-kg!* (constantly reprojection)]
      (let [answer (post-write/await-pass! {:file file :scope "post-write-test"
                                            :commit-id commit-id})]
        (pw/await-passes!)
        {:outcome answer
         :settled (:outcome (first (post-write/recent-settled commit-id)))
         :owed?   (owed? commit-id)}))))

(defn- pass-rows []
  (into (sorted-map)
        (for [[label index reprojection]
              [[:indexed {:ok? true} {:snippets 1}]
               [:index-failed {:ok? false :error "offline"} {:snippets 1}]
               [:reprojection-failed {:ok? true} nil]
               [:reprojection-reported-errors {:ok? true}
                {:snippets 0 :edges 0 :errors ["lsp down"] :needs-rescan true}]
               [:both-failed {:ok? false :error "offline"} nil]]]
          [label (pass-row index reprojection)])))

(deftrifecta post-write-pass post-write/await-pass!
  {:golden-path golden-path
   :golden-expr (pass-rows)
   :gen (gen/hash-map :file gen/string-alphanumeric
                      :scope (gen/return "post-write-test")
                      :commit-id (gen/return nil))
   :num-tests 20
   :pred (fn [answer] (m/validate outcome/ReindexOutcome answer))
   :mutations [["always-indexed" (fn [_] {:reindex :indexed})]
               ["pending-forever" (fn [_] {:reindex :pending})]
               ["never-reproject"
                (fn [receipt]
                  (binding [post-write/*reproject-kg!* (constantly nil)]
                    (real-await-pass! receipt)))]]
   :assert (fn []
             (is (= (golden/read-golden
                     (golden/anchor 'hive-carto.carto-editing.post-write-test golden-path))
                    (pass-rows))))})

(deftest a-pass-past-its-deadline-answers-pending-and-still-settles
  (let [release   (promise)
        file      "/tmp/post-write-slow.clj"
        commit-id (owed-commit! file)
        receipt   (atom {:journaled? true})]
    (binding [post-write/*reindex-timeout-ms* 50
              post-write/*reindex-file!*      (fn [_] @release {:ok? true})
              progress/*receipt*              receipt]
      (let [answer (post-write/await-pass! {:file file :scope "post-write-test"
                                            :commit-id commit-id})]
        (testing "the caller is answered at the deadline, and nothing is cleared yet"
          (is (= {:reindex :pending :reason "reindex deadline 50 ms exceeded"} answer))
          (is (owed? commit-id)))
        (deliver release true)
        (pw/await-passes!)
        (testing "the pass was not cancelled: it settles, on the receipt too"
          (is (= {:reindex :indexed} (:index-outcome @receipt)))
          (is (not (owed? commit-id))))))))

(deftest a-pending-pass-is-read-back-settled-with-its-evidence
  (let [release   (promise)
        file      "/tmp/post-write-evidence.go"
        commit-id (owed-commit! file)
        searched  [{:scope "acme@feat~x" :indexed? true}]]
    (binding [post-write/*reindex-timeout-ms* 50
              post-write/*reindex-file!*      (fn [_] @release
                                                {:ok? true :forms-indexed 4 :searched searched})]
      (let [answer (post-write/await-pass! {:file file :scope "acme@feat~x"
                                            :commit-id commit-id})]
        (testing "the caller saw pending, and nothing settled for this commit yet"
          (is (= :pending (:reindex answer)))
          (is (empty? (post-write/recent-settled commit-id))))
        (deliver release true)
        (pw/await-passes!)
        (testing "once it settles, the commit's outcome and evidence are readable by id"
          (let [[row & more] (post-write/recent-settled commit-id)]
            (is (nil? more) "one pass, one row")
            (is (= {:commit-id (str commit-id) :file file :scope "acme@feat~x"}
                   (select-keys row [:commit-id :file :scope])))
            (is (= {:reindex :indexed
                    :evidence {:valid? true :forms-indexed 4 :searched searched}}
                   (:outcome row)))
            (is (= row (first (post-write/recent-settled))) "newest first")))))))

(deftest a-settled-outcome-outlives-the-process-that-ran-the-pass
  (let [file      "/tmp/post-write-durable.go"
        commit-id (owed-commit! file)
        searched  [{:scope "acme@feat~x" :indexed? true}]]
    (binding [post-write/*reindex-file!* (constantly {:ok? true :forms-indexed 2 :searched searched})]
      (post-write/await-pass! {:file file :scope "acme@feat~x" :commit-id commit-id})
      (pw/await-passes!))
    (testing "the outcome is on the commit in the store"
      (is (= {:reindex :indexed :evidence {:valid? true :forms-indexed 2 :searched searched}}
             (settled-outcome/lookup commit-id))))
    (testing "with the in-process registry gone (a restart), the commit-id still answers"
      (reset! @#'post-write/settled ())
      (is (= [{:commit-id (str commit-id) :source :store
               :outcome {:reindex :indexed :evidence {:valid? true :forms-indexed 2 :searched searched}}}]
             (post-write/recent-settled commit-id))))
    (testing "an unknown commit is never minted by recording an outcome for it"
      (is (false? (settled-outcome/record! "no-such-commit" {:reindex :indexed})))
      (is (nil? (settled-outcome/lookup "no-such-commit")))
      (is (= [] (post-write/recent-settled "no-such-commit"))))))

(deftest held-passes-never-reject-a-later-one
  ;; Before CWF-1 the pool had 2 workers and 16 queue slots, so the 19th
  ;; pass was rejected with "pool saturated". A virtual thread per pass has
  ;; no queue to fill: the later pass runs to completion and clears its marker.
  (let [release   (promise)
        file      "/tmp/post-write-saturated.clj"
        commit-id (owed-commit! file)]
    (try
      (binding [post-write/*reindex-timeout-ms* 1
                post-write/*reindex-file!*      (fn [_] @release {:ok? true})
                ;; This test is about the thread ceiling, not the index gate.
                exec/*gates* (exec/make-gates {:kg-permits 1 :journal-permits 1
                                               :index-permits 32 :gate-timeout-ms 20000})]
        (dotimes [i 18]
          (post-write/await-pass! {:file (str "/tmp/post-write-held-" i ".clj")
                                   :scope "post-write-test"})))
      (let [answer (post-write/await-pass! {:file file :scope "post-write-test"
                                            :commit-id commit-id})]
        (is (not= :error (:reindex answer)))
        (is (loop [n 0] (cond (not (owed? commit-id)) true
                              (> n 200) false
                              :else (do (Thread/sleep 25) (recur (inc n)))))
            "the later pass settled its commit while the 18 are still held"))
      (finally
        (deliver release true)
        (pw/await-passes!)))))

(deftest an-error-thrown-by-a-port-settles-the-receipt-and-keeps-the-commit-owed
  ;; Fails on 60b88d7: r/try-effect* catches Exception only, so an
  ;; AssertionError escaped the pass; the receipt stayed :pending forever.
  (let [file      "/tmp/post-write-assert.clj"
        commit-id (owed-commit! file)
        receipt   (atom {:journaled? true})]
    (binding [post-write/*reproject-kg!* (fn [_ _] (throw (AssertionError. "invariant broke")))
              progress/*receipt*         receipt]
      (post-write/await-pass! {:file file :scope "post-write-test" :commit-id commit-id})
      (pw/await-passes!)
      (let [settled (:index-outcome @receipt)]
        (is (= :error (:reindex settled)))
        (is (str/includes? (str (:reason settled)) "invariant broke"))
        (is (owed? commit-id))))))

(deftest a-pass-submitted-under-a-cancelled-token-runs-to-completion
  ;; Fails on 60b88d7: the pool conveyed the caller's cancelled token into
  ;; the pass, so a nested check-cancelled! aborted the "never cancelled" pass.
  (let [file      "/tmp/post-write-cancelled.clj"
        commit-id (owed-commit! file)
        token     (admission/new-token)
        seen      (atom nil)]
    (admission/cancel! token)
    (binding [admission/*cancel-token* token
              admission/*admitted*     :edit
              post-write/*reproject-kg!*
              (fn [_ _]
                (reset! seen {:token admission/*cancel-token* :lane admission/*admitted*})
                (admission/check-cancelled!)
                {:snippets 1 :edges 0 :errors []})]
      (post-write/await-pass! {:file file :scope "post-write-test" :commit-id commit-id})
      (pw/await-passes!)
      (is (= {:token nil :lane nil} @seen))
      (is (not (owed? commit-id)) "the pass completed and cleared its marker"))))
