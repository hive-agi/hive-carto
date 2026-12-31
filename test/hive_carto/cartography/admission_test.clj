;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.admission-test
  "Card [CARTO-SCALE-T2] 20260914120909-7b14b1d8: carto work is admitted per
   lane, rejected loudly when a lane is full, and holds its permit until the
   work really ends."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-carto.cartography.admission :as adm]
            [hive-carto.cartography.tools :as tools]))

(use-fixtures :each
  (fn [t]
    (adm/configure! {:read  {:permits 2 :max-waiting 1 :wait-ms 200}
                     :heavy {:permits 1 :max-waiting 0 :wait-ms 100}})
    (try (t) (finally (adm/configure!)))))

(deftest commands-map-to-lanes
  (is (= :read (adm/lane-of "carto_callers" {})))
  (is (= :read (adm/lane-of "carto_refs" {})))
  (is (= :heavy (adm/lane-of "carto_refs" {:source "live"})))
  (is (= :heavy (adm/lane-of "structural-grep" {})))
  (is (= :edit (adm/lane-of "write-form" {})))
  (is (= :index (adm/lane-of "sync" {})))
  (testing "control commands are never admitted"
    (doseq [c ["multi" "status" "cancel" "help" "describe"]]
      (is (nil? (adm/lane-of c {})) c))))

(deftest a-full-lane-with-a-full-queue-rejects-at-once
  (let [a (adm/admit! :heavy)
        t0 (System/nanoTime)
        b (adm/admit! :heavy)]
    (is (:release a))
    (is (= :queue-full (:rejected b)))
    (is (< (/ (- (System/nanoTime) t0) 1e6) 50) "no waiting when the queue is full")
    (is (= {:running 1 :permits 1} (select-keys b [:running :permits])))
    (is (re-find #"not started" (adm/rejection-message "structural-grep" b)))
    ((:release a))
    (is (:release (adm/admit! :heavy)) "the released permit admits the next call")))

(deftest a-queued-call-is-admitted-when-a-permit-frees-or-times-out
  (let [a (adm/admit! :read)
        b (adm/admit! :read)]
    (testing "wait budget exhausted -> :wait-timeout"
      (let [c (adm/admit! :read)]
        (is (= :wait-timeout (:rejected c)))))
    (testing "a permit released while waiting admits the waiter"
      (let [waiter (future (adm/admit! :read))]
        (Thread/sleep 50)
        ((:release a))
        (is (:release @waiter))))
    ((:release b))))

(deftest release-is-idempotent
  (let [a (adm/admit! :heavy)]
    ((:release a))
    ((:release a))
    (is (= 0 (get-in (adm/snapshot) [:heavy :running])))
    (is (:release (adm/admit! :heavy)))
    (is (= :queue-full (:rejected (adm/admit! :heavy)))
        "a double release must not mint a second permit")))

(deftest nested-admission-takes-no-second-permit
  (let [outer (adm/admit! :heavy)]
    (binding [adm/*admitted* :heavy]
      (let [inner (adm/admit! :heavy)]
        (is (:release inner))
        (is (nil? (:rejected inner)))))
    ((:release outer))))

(defn- running [lane] (get-in (adm/snapshot) [lane :running]))

(defn- spin-until
  "Busy-wait on `done?` WITHOUT an interruptible call, the shape of CPU-bound
   work (an AST walk, a hash sweep) that `future-cancel` cannot stop."
  [done?]
  (loop [] (when-not (done?) (Thread/onSpinWait) (recur))))

(deftest a-timed-out-call-keeps-its-permit-until-its-work-ends
  (let [invoke  @#'tools/invoke-with-timeout
        gate    (promise)
        handler (fn [_]
                  (spin-until #(realized? gate))
                  {:content [{:type "text" :text "done"}]})
        first   (invoke "structural-grep" handler {} 50)]
    (is (re-find #"timed out" (pr-str first)))
    (is (= 1 (running :heavy)) "the runaway still holds the heavy permit")
    (is (re-find #"not started" (pr-str (invoke "structural-grep" handler {} 50)))
        "a new heavy call is turned away instead of stacking")
    (deliver gate true)
    (Thread/sleep 200)
    (is (= 0 (running :heavy)) "the permit returns when the work ends")))

(deftest a-timed-out-call-is-asked-to-stop
  (let [invoke  @#'tools/invoke-with-timeout
        stopped (promise)
        handler (fn [_]
                  (try
                    (loop [] (adm/check-cancelled!) (Thread/onSpinWait) (recur))
                    (catch clojure.lang.ExceptionInfo e
                      (deliver stopped (:tag (ex-data e)))
                      (throw e))))]
    (invoke "carto_callers" handler {} 50)
    (is (= :carto/cancelled (deref stopped 2000 :still-running)))
    (Thread/sleep 100)
    (is (= 0 (running :read)))))

(deftest an-admitted-call-returns-its-permit-on-success-and-on-failure
  (let [invoke @#'tools/invoke-with-timeout]
    (invoke "carto_callers" (fn [_] {:content []}) {} 1000)
    (invoke "carto_callers" (fn [_] (throw (ex-info "boom" {}))) {} 1000)
    (invoke "carto_callers" (fn [_] {:content []}) {} nil)
    (is (= 0 (running :read)))))

(deftest cancellation-token
  (is (not (adm/cancelled?)) "outside a call nothing is cancelled")
  (adm/check-cancelled!)
  (let [token (adm/new-token)]
    (binding [adm/*cancel-token* token]
      (adm/check-cancelled!)
      (adm/cancel! token)
      (is (adm/cancelled?))
      (is (= :carto/cancelled
             (try (adm/check-cancelled!) nil
                  (catch clojure.lang.ExceptionInfo e (:tag (ex-data e)))))))))

(deftest occupant-view-is-pure
  (is (= {:command    "auto"
          :scope      "/r"
          :started-at "1970-01-01T00:00:01Z"
          :running-ms 10000
          :timed-out? true
          :timed-out-ms-ago 6000}
         (adm/occupant-view {:command "auto" :scope "/r" :caller nil
                             :started-at 1000 :timed-out-at 5000}
                            11000)))
  (is (= {:command "sync" :scope "s" :caller "ling-1"
          :started-at "1970-01-01T00:00:00Z" :running-ms 0 :timed-out? false}
         (adm/occupant-view {:command "sync" :scope "s" :caller "ling-1" :started-at 0} 0))))

(deftest a-rejection-names-who-holds-the-lane
  (let [a (adm/admit! :heavy {:command "structural-grep" :scope "/repo/a"
                              :caller "ling-1" :started-at 1000})
        b (adm/admit! :heavy {:command "impact" :scope "/repo/b" :caller "ling-2"})]
    (is (= :queue-full (:rejected b)))
    (is (= [{:command "structural-grep" :scope "/repo/a" :caller "ling-1"}]
           (mapv #(select-keys % [:command :scope :caller]) (:occupants b))))
    (let [msg (adm/rejection-message "impact" b)]
      (is (re-find #"structural-grep" msg))
      (is (re-find #"/repo/a" msg))
      (is (re-find #"ling-1" msg)))
    (is (= ["structural-grep"]
           (mapv :command (get-in (adm/snapshot) [:heavy :occupants]))))
    ((:release a))
    (is (empty? (get-in (adm/snapshot) [:heavy :occupants]))
        "a released call leaves the occupant list")))

(deftest a-timed-out-call-stays-visible-as-timed-out
  (let [invoke  @#'tools/invoke-with-timeout
        gate    (promise)
        handler (fn [_]
                  (spin-until #(realized? gate))
                  {:content [{:type "text" :text "done"}]})]
    (invoke "structural-grep" handler {:scope "repo-x"} 50)
    (let [[occ :as occs] (get-in (adm/snapshot) [:heavy :occupants])]
      (is (= 1 (count occs)))
      (is (= "structural-grep" (:command occ)))
      (is (= "repo-x" (:scope occ)))
      (is (true? (:timed-out? occ)) "the runaway is named as timed out, not hidden"))
    (let [refusal (pr-str (invoke "impact" handler {} 50))]
      (is (re-find #"its caller timed out" refusal))
      (is (re-find #"structural-grep on repo-x" refusal)))
    (deliver gate true)
    (Thread/sleep 200)
    (is (empty? (get-in (adm/snapshot) [:heavy :occupants])))))

(deftest lanes-view-shows-the-index-lane-and-every-busy-lane
  (let [a (adm/admit! :heavy {:command "impact" :scope "/r"})
        v (adm/lanes-view)]
    (is (contains? v :index) "the index lane is always shown")
    (is (= ["impact"] (mapv :command (get-in v [:heavy :occupants]))))
    (is (not (contains? v :edit)) "an idle lane is left out")
    ((:release a))))
