;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.polyglot.background-test
  "`auto`'s polyglot leg is dispatched, never run on the caller's thread.
   Registry transitions are pure; the dispatch is tested with an injected
   submit! that holds the thunk, so no thread races the assertions."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.handlers.polyglot :as polyglot]
            [hive-carto.cartography.handlers.polyglot.background :as bg]
            [hive-carto.cartography.scan.polyglot.cbm :as cbm]
            [hive-carto.cartography.scan.polyglot.ports :as ports]))

(defrecord StubAnalyzer [available? calls]
  ports/IPolyglotAnalyzer
  (-provider-id [_] :stub)
  (-available? [_] available?)
  (-row-spec [_] cbm/row-spec)
  (-ensure-index! [_ dir _]
    (swap! calls conj dir)
    {:handle (str "stub:" dir) :indexed? true})
  (-nodes [_ _] [])
  (-edges [_ _] []))

(defn- held-submit
  "A submit! that keeps the thunk instead of running it."
  []
  (let [held (atom [])]
    {:held held :submit! (fn [thunk] (swap! held conj thunk) nil)}))

(defn- deps
  [jobs submit! run-leg!]
  {:jobs          jobs
   :submit!       submit!
   :run-leg!      run-leg!
   :now-ms        (let [t (atom 0)] #(swap! t + 1000))
   :new-id        (let [n (atom 0)] #(str "pg-" (swap! n inc)))
   :project-id-of identity})

;; =============================================================================
;; Pure registry
;; =============================================================================

(deftest registry-transitions-are-pure
  (let [j0 {}
        j1 (bg/start-job j0 {:scan-id "a" :scope "/r" :project-id "r" :started-at 0})
        j2 (bg/finish-job j1 "a" {:strategy :cold :indexed? true} 5000)]
    (is (= :running (get-in j1 ["a" :status])))
    (is (= "a" (:scan-id (bg/in-flight j1 "r"))))
    (is (nil? (bg/in-flight j2 "r")) "a finished job is not in flight")
    (is (= :done (get-in j2 ["a" :status])))
    (is (= {:strategy :cold :indexed? true} (get-in j2 ["a" :report])))
    (testing "a failed leg finishes as :error"
      (is (= :error (get-in (bg/finish-job j1 "a" {:strategy :none :reason :leg-failed} 1)
                            ["a" :status]))))
    (testing "starting a new job drops the finished ones of the same scope"
      (let [j3 (bg/start-job j2 {:scan-id "b" :scope "/r" :project-id "r" :started-at 6000})]
        (is (= #{"b"} (set (keys j3))))))
    (testing "the view reports elapsed time and the report"
      (is (= {:scan-id "a" :scope "/r" :status "done" :started-at "1970-01-01T00:00:00Z"
              :elapsed-ms 5000 :report {:strategy :cold :indexed? true}}
             (bg/job-view (get j2 "a") 9000))))
    (is (= "a" (:scan-id (bg/latest-job j2 "r"))))
    (is (= "a" (:scan-id (bg/latest-job j2 "/r"))) "found by the raw scope too")))

;; =============================================================================
;; Dispatch
;; =============================================================================

(deftest dispatch-returns-a-scan-id-without-running-the-leg
  (let [{:keys [held submit!]} (held-submit)
        ran  (atom 0)
        jobs (atom {})
        out  (bg/dispatch-leg!* (deps jobs submit! (fn [_] (swap! ran inc) {:strategy :cold :indexed? true}))
                                {:scope "/big/rust" :polyglot-mode :force})]
    (is (= :dispatched (:strategy out)))
    (is (= "started" (:status out)))
    (is (= "pg-1" (:scan-id out)))
    (is (zero? @ran) "the caller's thread never ran the leg")
    (is (= :running (:status (get @jobs "pg-1"))))
    ((first @held))
    (is (= 1 @ran))
    (is (= :done (:status (get @jobs "pg-1"))))
    (is (= {:strategy :cold :indexed? true} (:report (get @jobs "pg-1"))))))

(deftest a-second-dispatch-joins-the-running-leg
  (let [{:keys [held submit!]} (held-submit)
        jobs (atom {})
        d    (deps jobs submit! (fn [_] {:strategy :cold}))
        a    (bg/dispatch-leg!* d {:scope "/r" :polyglot-mode :force})
        b    (bg/dispatch-leg!* d {:scope "/r" :polyglot-mode :force})]
    (is (= "started" (:status a)))
    (is (= "running" (:status b)))
    (is (= (:scan-id a) (:scan-id b)))
    (is (= 1 (count @held)) "no second leg is submitted")))

(deftest an-off-leg-is-answered-inline
  (let [{:keys [held submit!]} (held-submit)
        out (bg/dispatch-leg!* (deps (atom {}) submit! (fn [_] (throw (ex-info "no" {}))))
                               {:scope "/r" :polyglot-mode :off})]
    (is (= {:strategy :off} out))
    (is (empty? @held))))

(deftest a-leg-that-throws-finishes-as-a-failed-job
  (let [jobs (atom {})
        out  (bg/dispatch-leg!* (deps jobs (fn [thunk] (thunk)) (fn [_] (throw (ex-info "engine exploded" {}))))
                                {:scope "/r" :polyglot-mode :force})
        job  (get @jobs (:scan-id out))]
    (is (= :dispatched (:strategy out)))
    (is (= :error (:status job)))
    (is (= :leg-failed (get-in job [:report :reason])))
    (is (re-find #"engine exploded" (get-in job [:report :message])))))

(deftest the-real-leg-runs-in-the-background-over-a-stub-analyzer
  (let [a    (->StubAnalyzer false (atom []))
        jobs (atom {})
        {:keys [held submit!]} (held-submit)
        dir  (.getCanonicalPath (java.io.File. (System/getProperty "user.dir")))
        out  (bg/dispatch-leg!* (deps jobs submit! polyglot/polyglot-leg!)
                                {:scope dir :analyzer a :polyglot-mode :force})]
    (is (= :dispatched (:strategy out)))
    ((first @held))
    (let [job (get @jobs (:scan-id out))]
      (is (= :done (:status job)))
      (is (= :analyzer-unavailable (get-in job [:report :reason])))
      (is (empty? @(:calls a))))))
