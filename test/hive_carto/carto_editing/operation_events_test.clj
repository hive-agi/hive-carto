;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.operation-events-test
  "Neutral operation-fact builders are pure; delivery is isolated."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive.events.observer :as observer]
            [hive-carto.carto-editing.operation-events :as sut]))

(defn- restore-observer-registry
  [f]
  (let [before (observer/observers)]
    (try
      (observer/clear-observers!)
      (f)
      (finally
        (observer/clear-observers!)
        (run! observer/register-observer! (vals before))))))

(use-fixtures :each restore-observer-registry)

(def ^:private all-events
  #{sut/planned-event sut/started-event sut/stage-event
    sut/completed-event sut/failed-event sut/rolled-back-event})

(defn- collect!
  [id sink]
  (observer/register-observer!
   (observer/on-events id all-events
                       (fn [context]
                         (swap! sink conj (get-in context [:coeffects :event]))))))

(deftest operation-context-mints-and-honours-correlation-id
  (testing "an absent correlation id is minted and shared with :op/id"
    (let [ctx (sut/operation-context {:scope "/tmp/x" :command :write-form})]
      (is (string? (:correlation/id ctx)))
      (is (= (:correlation/id ctx) (:op/id ctx)))
      (is (= "write-form" (:op/command ctx)))
      (is (= "/tmp/x" (:scope ctx)))
      (is (false? (:preview? ctx)))
      (is (= "carto" (:actor/id ctx)))))

  (testing "an explicit correlation id is preserved verbatim"
    (is (= "corr-1"
           (:correlation/id (sut/operation-context {:correlation-id "corr-1"})))))

  (testing "blank inputs fall back rather than producing blank labels"
    (let [ctx (sut/operation-context {:correlation-id "  " :scope "" :command nil})]
      (is (not= "  " (:correlation/id ctx)))
      (is (= "unknown" (:scope ctx)))
      (is (= "apply-patch!" (:op/command ctx))))))

(deftest operation-context-resolves-the-actor
  (testing "the bound boundary actor stamps a context that names none"
    (binding [sut/*actor-id* "ling-7"]
      (is (= "ling-7" (:actor/id (sut/operation-context {:command :write-form}))))))

  (testing "a caller-supplied :actor-id wins over the bound one"
    (binding [sut/*actor-id* "ling-7"]
      (is (= "explicit"
             (:actor/id (sut/operation-context {:actor-id "explicit"}))))))

  (testing "a blank binding falls back to \"carto\""
    (binding [sut/*actor-id* "  "]
      (is (= "carto" (:actor/id (sut/operation-context {})))))))

(deftest snapshot-refs-digest-present-and-mark-absent-files
  (let [snapshot {"/b.clj" "(ns b)" "/a.clj" :hive-carto.carto-editing.patch-apply/absent}
        refs (sut/snapshot-refs snapshot)]
    (testing "refs are ordered by path"
      (is (= ["/a.clj" "/b.clj"] (mapv :path refs))))
    (testing "existing content carries a digest and byte count"
      (let [present (second refs)]
        (is (= 64 (count (:sha256 present))))
        (is (= 6 (:bytes present)))))
    (testing "missing content is marked absent without a digest"
      (let [absent (first refs)]
        (is (true? (:absent? absent)))
        (is (nil? (:sha256 absent)))))
    (testing "absent paths are reported separately"
      (is (= ["/a.clj"] (sut/absent-paths snapshot))))))

(deftest terminal-facts-are-silent-for-a-preview
  (is (= [] (sut/terminal-facts {:preview? true} (r/ok {:preview? true})))))

(deftest terminal-facts-report-success-with-verification
  (let [ctx (sut/operation-context {:command "write-form"})
        [[event-id payload] :as facts]
        (sut/terminal-facts ctx (r/ok {:ops-executed 2
                                       :files-changed ["/a.clj"]
                                       :verified? true
                                       :load-verify {:load-ok? true
                                                     :load-results []}}))]
    (is (= 1 (count facts)))
    (is (= sut/completed-event event-id))
    (is (= :succeeded (:stage payload)))
    (is (= :succeeded (:status payload)))
    (is (= ["/a.clj"] (:files payload)))
    (is (= 2 (:ops-executed payload)))
    (is (= :passed (get-in payload [:verification :status])))
    (is (= #{"isomorphism" "load-verify"}
           (set (map :id (get-in payload [:verification :checks])))))
    (is (= (:correlation/id ctx) (:correlation/id payload)))
    (is (string? (:time/finished-at payload)))))

(deftest terminal-facts-report-a-failed-verification-as-failed
  (let [[_ payload] (first (sut/terminal-facts
                            (sut/operation-context {})
                            (r/ok {:ops-executed 1
                                   :files-changed []
                                   :verified? true
                                   :load-verify {:load-ok? false
                                                 :load-results []}})))]
    (is (= :failed (get-in payload [:verification :status])))))

(deftest rollback-error-kinds-emit-failure-then-rollback
  (doseq [kind sut/rollback-error-kinds]
    (testing (str kind " reports both a failure and a rollback fact")
      (let [ctx (sut/operation-context {})
            facts (sut/terminal-facts ctx (r/err kind {:rollback-ok? true}))
            [[failed-id failed-payload] [rolled-id rolled-payload]] facts]
        (is (= 2 (count facts)))
        (is (= sut/failed-event failed-id))
        (is (= kind (:error failed-payload)))
        (is (= :failed (get-in failed-payload [:verification :status])))
        (is (= sut/rolled-back-event rolled-id))
        (is (true? (:rollback-ok? rolled-payload)))
        (is (= (:correlation/id ctx)
               (:correlation/id failed-payload)
               (:correlation/id rolled-payload)))))))

(deftest an-incomplete-rollback-is-reported-as-such
  (let [[_ [_ payload]] (sut/terminal-facts (sut/operation-context {})
                                            (r/err :rollback {:rollback-ok? false}))]
    (is (false? (:rollback-ok? payload)))
    (is (re-find #"incomplete" (:summary payload)))))

(deftest a-refusal-before-effect-emits-no-rollback-fact
  (let [facts (sut/terminal-facts (sut/operation-context {})
                                  (r/err :patch/outside-scope {:path "/etc/passwd"}))]
    (is (= 1 (count facts)))
    (is (= sut/failed-event (ffirst facts)))))

(deftest emitted-facts-reach-registered-observers
  (let [sink (atom [])
        ctx (sut/operation-context {:command "write-form"})]
    (collect! ::sink sink)
    (sut/emit! [(sut/started-fact ctx {:files ["/a.clj"]})])
    (let [[[event-id payload]] @sink]
      (is (= sut/started-event event-id))
      (is (= :apply (:stage payload)))
      (is (= ["/a.clj"] (:files payload))))))

(deftest an-observer-failure-cannot-affect-the-transaction
  (let [sink (atom [])
        ctx (sut/operation-context {})]
    (observer/register-observer!
     (observer/on-events ::boom all-events
                         (fn [_] (throw (ex-info "observer exploded" {})))))
    (collect! ::sink sink)
    (testing "emission returns normally despite a throwing observer"
      (is (nil? (sut/emit! [(sut/completed-fact ctx {:files []})]))))
    (testing "sibling observers still receive the fact"
      (is (= 1 (count @sink))))))

(deftest malformed-facts-are-dropped-rather-than-thrown
  (is (nil? (sut/notify! ["not-a-keyword" {}])))
  (is (nil? (sut/notify! [:carto/operation-started "not-a-map"])))
  (is (nil? (sut/emit! nil))))
