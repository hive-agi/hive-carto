(ns hive-carto.candidate.overlay-test
  "The overlay must leave the territory exactly as it found it."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.read.verify-iso :as verify-iso]
            [hive-carto.candidate.observe :as observe]
            [hive-carto.candidate.overlay :as overlay]
            [hive-dsl.result :as r])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util.concurrent CountDownLatch TimeUnit)))

(def ^:private original
  "(ns demo.overlay)\n\n(defn kept [] :kept)\n")

(defn- tmp-dir
  []
  (str (Files/createTempDirectory "candidate-overlay"
                                  (make-array FileAttribute 0))))

(defn- source-file!
  [dir]
  (let [file (io/file dir "overlay_subject.clj")]
    (spit file original)
    (.getAbsolutePath file)))

(defn- insert-op
  [file body]
  (patch/carto-patch :patch/insert-form
                     {:file file :body body :after nil}))

(defn- overlay-for-scope
  [scope resolve-file]
  (:ok (overlay/working-tree-overlay scope resolve-file)))

(defn- overlay-for
  [resolve-file]
  (overlay-for-scope "candidate-overlay-test" resolve-file))

(deftest a-materialized-body-sees-the-patched-tree
  (let [file (source-file! (tmp-dir))
        seen (atom nil)
        result (overlay/run-overlay
                (overlay-for (constantly nil))
                {:overlay/patch (insert-op file "(defn added [] :added)")}
                (fn [_]
                  (reset! seen (slurp file))
                  (r/ok :body-ran)))]
    (is (r/ok? result))
    (is (= :body-ran (:overlay/value (:ok result))))
    (testing "the body observed the materialization"
      (is (re-find #"added" @seen)))
    (testing "the tree is restored byte-for-byte"
      (is (= original (slurp file))))
    (testing "the receipt reports a clean overlay"
      (let [rcpt (:overlay/receipt (:ok result))]
        (is (= :clean (:overlay/status rcpt)))
        (is (true? (:overlay/materialized? rcpt)))
        (is (true? (:overlay/rollback-ok? rcpt)))
        (is (= 1 (:overlay/ops-total rcpt)))
        (is (= 1 (:overlay/ops-applied rcpt)))
        (is (= [file] (:overlay/files rcpt)))))))

(deftest a-thrown-body-still-restores-the-tree
  (let [file (source-file! (tmp-dir))
        result (overlay/run-overlay
                (overlay-for (constantly nil))
                {:overlay/patch (insert-op file "(defn added [] :added)")}
                (fn [_] (throw (ex-info "body exploded" {}))))]
    (is (r/err? result))
    (is (= :overlay/body-threw (:error result)))
    (is (= original (slurp file)))
    (is (= :clean (get-in result [:overlay/receipt :overlay/status])))))

(deftest a-non-result-body-is-refused-and-restored
  (let [file (source-file! (tmp-dir))
        result (overlay/run-overlay
                (overlay-for (constantly nil))
                {:overlay/patch (insert-op file "(defn added [] :added)")}
                (fn [_] :not-a-result))]
    (is (r/err? result))
    (is (= :overlay/non-result-body (:error result)))
    (is (= original (slurp file)))))

(deftest an-unresolvable-target-is-refused-before-any-op-runs
  (let [file (source-file! (tmp-dir))
        result (overlay/run-overlay
                (overlay-for (constantly nil))
                {:overlay/patch
                 (patch/concat-patch
                  (insert-op file "(defn added [] :added)")
                  (patch/carto-patch :patch/replace-form
                                     {:qn "demo.unknown/gone"
                                      :new-body "(defn gone [] :gone)"}))}
                (fn [_] (r/ok :never)))]
    (is (r/err? result))
    (is (= :overlay/unresolvable-targets (:error result)))
    (testing "nothing was materialized, so no receipt and no change"
      (is (nil? (:overlay/receipt result)))
      (is (= original (slurp file))))))

(deftest an-empty-patch-is-refused
  (let [result (overlay/run-overlay
                (overlay-for (constantly nil))
                {:overlay/patch patch/empty-patch}
                (fn [_] (r/ok :never)))]
    (is (r/err? result))
    (is (= :overlay/empty-patch (:error result)))))

(deftest a-failed-op-restores-and-never-runs-the-body
  (let [file (source-file! (tmp-dir))
        ran? (atom false)
        result (overlay/run-overlay
                (overlay-for (constantly file))
                {:overlay/patch
                 (patch/concat-patch
                  (insert-op file "(defn added [] :added)")
                  (patch/carto-patch :patch/replace-form
                                     {:qn "demo.overlay/absent"
                                      :file file
                                      :new-body "(defn absent [] :absent)"}))}
                (fn [_] (reset! ran? true) (r/ok :never)))]
    (is (r/err? result))
    (is (= :overlay/materialization-failed (:error result)))
    (is (false? @ran?))
    (is (= original (slurp file)))
    (let [rcpt (:overlay/receipt result)]
      (is (= :clean (:overlay/status rcpt)))
      (is (false? (:overlay/materialized? rcpt)))
      (is (= 1 (:overlay/ops-applied rcpt)))
      (is (= 2 (:overlay/ops-total rcpt))))))

(deftest a-qn-only-op-is-placed-through-the-injected-resolver
  (let [file (source-file! (tmp-dir))
        ops (patch/flatten-patch
             (patch/carto-patch :patch/replace-form
                                {:qn "demo.overlay/kept"
                                 :new-body "(defn kept [] :changed)"}))]
    (is (= [file] (overlay/touched-files ops (constantly file))))
    (is (empty? (overlay/unresolved-ops ops (constantly file))))))

(deftest the-receipt-digest-is-a-function-of-the-receipt
  (let [base {:files ["a.clj"] :ops-total 2 :ops-applied 2
              :rollback-ok? true :materialized? true}]
    (is (= (overlay/receipt base) (overlay/receipt base)))
    (is (not= (:overlay/digest (overlay/receipt base))
              (:overlay/digest
               (overlay/receipt (assoc base :ops-applied 1)))))))

(deftest a-failed-restore-reads-as-dirty
  (is (= :dirty
         (:overlay/status
          (overlay/receipt {:files [] :ops-total 1 :ops-applied 1
                            :rollback-ok? false :materialized? true})))))

(deftest overlapping-previews-serialize-through-index-restoration
  (testing "[CANDIDATE-OVERLAY-CONCURRENCY] one scope is one preview lease"
    (let [scope (tmp-dir)
          file (source-file! scope)
          first-patch (insert-op file "(defn first-preview [] :first)")
          second-patch (insert-op file "(defn second-preview [] :second)")
          index-image (atom original)
          materializations (atom [])
          reconforms (atom 0)
          second-index-seen (atom nil)
          first-entered (CountDownLatch. 1)
          second-started (CountDownLatch. 1)
          second-entered (CountDownLatch. 1)
          release-first (CountDownLatch. 1)
          observer-for
          (fn []
            (observe/->OverlayPatchObserver
             scope nil (overlay-for-scope scope (constantly nil)) (atom {})))
          first-observer (observer-for)
          second-observer (observer-for)]
      (with-redefs [verify-iso/verify-isomorphism
                    (fn [_]
                      (let [disk (slurp file)]
                        (cond
                          (re-find #"first-preview" disk)
                          (do
                            (swap! materializations conj :first)
                            (reset! index-image disk)
                            (.countDown first-entered)
                            (.await release-first 5 TimeUnit/SECONDS)
                            {:fixture/preview :first})

                          (re-find #"second-preview" disk)
                          (do
                            (swap! materializations conj :second)
                            (reset! second-index-seen @index-image)
                            (reset! index-image disk)
                            (.countDown second-entered)
                            {:fixture/preview :second})

                          :else
                          {:fixture/unexpected-disk disk})))
                    observe/behavior-verdict (constantly nil)
                    observe/observe-state!
                    (fn [_ _ _]
                      (r/ok {:fixture/disk (slurp file)}))
                    observe/state->world
                    (fn [observed-scope state]
                      (r/ok {:fixture/scope observed-scope
                             :fixture/state state}))
                    observe/reconform!
                    (fn [_ files]
                      (swap! reconforms inc)
                      (reset! index-image (slurp (first files))))
                    observe/restore-var-image! (fn [& _] true)]
        (let [first-result
              (future
                (observe/observe-patch!
                 first-observer first-patch :first-basis))]
          (is (.await first-entered 5 TimeUnit/SECONDS)
              "first preview materialized")
          (let [second-result
                (future
                  (.countDown second-started)
                  (observe/observe-patch!
                   second-observer second-patch :second-basis))]
            (try
              (is (.await second-started 5 TimeUnit/SECONDS)
                  "overlapping caller started")
              (is (false? (.await second-entered 200 TimeUnit/MILLISECONDS))
                  "second preview cannot enter before first reconforms")
              (finally
                (.countDown release-first)))
            (let [first-outcome (deref first-result 5000 ::timeout)
                  second-outcome (deref second-result 5000 ::timeout)]
              (is (not= ::timeout first-outcome))
              (is (not= ::timeout second-outcome))
              (is (= [:first :second] @materializations))
              (is (= original @second-index-seen)
                  "second preview starts from the restored index image")
              (is (= 2 @reconforms))
              (doseq [outcome [first-outcome second-outcome]]
                (is (r/ok? outcome))
                (is (= :clean
                       (get-in outcome
                               [:ok :observation/receipt :overlay/status])))
                (is (true?
                     (get-in outcome
                             [:ok :observation/receipt
                              :overlay/rollback-ok?]))))
              (is (= original (slurp file)))
              (is (= original @index-image)))))))))
