;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.refactor-queue-test
  "refactor-queue's pure core over literal rows and stub ports."
  (:require [clojure.test :refer [deftest is testing are]]
            [hive-carto.cartography.handlers.refactor-queue :as rq]
            [hive-carto.cartography.tools :as tools]
            [hive-carto.cartography.admission :as admission]))

(def ^:private smell
  {:qn "a/hot" :file "/r/src/a.clj" :kind :nesting-depth
   :metrics {:nesting-depth 8} :dimensions [:nesting-depth]})

(def ^:private plannable-row
  {:qn "a/hot" :file "/r/src/a.clj" :line 3 :score 60.0 :worst :nesting-depth
   :proposal {:refactor :extract-stage :formula-smell smell}})

(def ^:private pointer-row
  {:qn "c/legacy" :file "/r/src/c.clj" :line 9 :score 1.5 :worst :arity
   :proposal {:refactor :parameter-object :command "carto recipe recipe=parameter-object"}})

(def ^:private preview
  {:command "carto_formula" :status :preview :formula :extract-stage
   :action-plan {:command "action_plan" :verb "extract-stage" :qn "a/hot" :cut-point [3 2]}})

(def ^:private ok-plan
  {:action_plan "ok" :verdict-id "v-1" :op-count 2 :law-ok? true
   :files-touched ["/r/src/a.clj"] :law-blocking [] :diff-preview {:x 1}})

(deftest limits-and-deadlines-are-clamped
  (are [v expected] (= expected (rq/clamp-limit v))
    nil 5, 3 3, "7" 7, 50 10, 0 5, -2 5, "x" 5)
  (are [v expected] (= expected (rq/clamp-deadline v))
    nil 60000, 1000 1000, "2500" 2500, 999999 110000, 0 60000))

(deftest formula-request-reads-the-proposal
  (are [row expected] (= expected (rq/formula-request row "s"))
    plannable-row {:ok {:smell (pr-str smell) :scope "s"}}
    pointer-row   {:error :refactor-queue/no-formula
                   :worst "arity" :refactor "parameter-object"
                   :command "carto recipe recipe=parameter-object"}))

(deftest plan-request-needs-a-preview-with-a-plan
  (are [env expected] (= expected (rq/plan-request env "s"))
    preview
    {:ok {:verb "extract-stage" :qn "a/hot" :cut-point [3 2]
          :scope "s" :verbosity "summary"}}

    {:status :no-match}
    {:error :refactor-queue/formula-refused
     :formula-status "no-match" :formula-error nil :stage nil}

    {:status :error :error :formula/insufficient-smell :stage :plan}
    {:error :refactor-queue/formula-refused
     :formula-status "error" :formula-error "formula/insufficient-smell" :stage "plan"}

    {:status :preview :formula :x}
    {:error :refactor-queue/formula-refused
     :formula-status "preview" :formula-error nil :stage nil}))

(deftest plan-outcome-projects-the-action-plan-summary
  (are [payload expected] (= expected (rq/plan-outcome payload))
    ok-plan
    {:status "ok" :verdict-id "v-1" :op-count 2 :law-ok? true
     :files-touched ["/r/src/a.clj"] :law-blocking []}

    {:action_plan "rejected" :reason "law/blocked" :blocking ["a"] :missing []}
    {:status "rejected" :reason "law/blocked" :law-blocking ["a"]}

    {:action_plan "rejected" :reason "missing-stage-file"
     :message "cannot resolve the caller's source file" :cut-point [1]}
    {:status "rejected" :reason "missing-stage-file"
     :message "cannot resolve the caller's source file"}

    {:action_plan "incomplete" :reason "no-patch"}
    {:status "incomplete" :reason "no-patch"}

    {:error "action_plan: qn (string) required"}
    {:status "error" :reason "action_plan: qn (string) required"}

    nil
    {:status "error" :reason "no-payload"}))

(deftest refusal-fields-tells-a-throw-from-a-refusal
  (are [res expected] (= expected (rq/refusal-fields res))
    {:error :refactor-queue/port-threw :message "boom"}
    {:status "error" :reason "refactor-queue/port-threw" :detail {:message "boom"}}

    {:error :refactor-queue/detector-threw}
    {:status "error" :reason "refactor-queue/detector-threw"}

    {:error :refactor-queue/no-formula :worst "arity" :command nil}
    {:status "refused" :reason "refactor-queue/no-formula" :detail {:worst "arity"}}

    {:error :refactor-queue/formula-refused :stage :plan :cut [1 2]}
    {:status "refused" :reason "refactor-queue/formula-refused"
     :detail {:stage ":plan" :cut "[1 2]"}}))

(defn- ports
  "Stub formula and plan ports answering the literal envelopes."
  [formula-answer plan-answer]
  {:scope "s"
   :formula-fn (fn [_] (if (instance? Throwable formula-answer) (throw formula-answer) formula-answer))
   :plan-fn    (fn [_] (if (instance? Throwable plan-answer) (throw plan-answer) plan-answer))})

(deftest plan-row-isolates-every-failure
  (are [row formula plan expected]
       (= expected (select-keys (rq/plan-row row (ports formula plan))
                                (keys expected)))
    plannable-row preview ok-plan
    {:qn "a/hot" :file "/r/src/a.clj" :score 60.0 :status "ok" :formula "extract-stage"
     :verb "extract-stage" :verdict-id "v-1" :op-count 2 :law-ok? true
     :files-touched ["/r/src/a.clj"]}

    pointer-row preview ok-plan
    {:qn "c/legacy" :status "refused" :reason "refactor-queue/no-formula"}

    plannable-row {:status :no-match} ok-plan
    {:status "refused" :reason "refactor-queue/formula-refused"}

    plannable-row (ex-info "formula boom" {}) ok-plan
    {:status "error" :reason "refactor-queue/port-threw"}

    plannable-row preview (ex-info "plan boom" {})
    {:status "error" :reason "refactor-queue/port-threw"}

    plannable-row preview {:action_plan "rejected" :reason "cut-point-out-of-range"}
    {:status "rejected" :reason "cut-point-out-of-range" :formula "extract-stage"}))

(deftest run-queue-ranks-and-honours-the-deadline
  (let [ticks  (atom [0 0 10 25])
        clock  (fn [] (let [t (first @ticks)] (swap! ticks #(if (next %) (vec (rest %)) %)) t))
        rows   [{:qn "a"} {:qn "b"} {:qn "c"}]
        out    (rq/run-queue rows {:clock clock :deadline-ms 20
                                   :run-fn (fn [row remaining]
                                             (assoc (rq/row-base row) :status "ok"
                                                    :remaining remaining))})]
    (is (= [1 2 3] (mapv :rank out)))
    (is (= ["ok" "ok" "skipped"] (mapv :status out)))
    (is (= [20 10] (keep :remaining out)) "each row is handed the budget left")
    (is (= "deadline" (:reason (last out))))))

(deftest a-budget-spent-on-entry-skips-every-row
  (are [deadline]
       (= [[1 "skipped" "deadline"] [2 "skipped" "deadline"]]
          (mapv (juxt :rank :status :reason)
                (rq/run-queue [{:qn "a"} {:qn "b"}]
                              {:clock       (constantly 0)
                               :deadline-ms deadline
                               :run-fn      (fn [_ _] (throw (ex-info "must not run" {})))})))
    0
    -5))

(deftest a-cancellation-skips-every-row-not-yet-planned
  (are [cancel-after expected-runs expected]
       (let [runs  (atom 0)
             out   (rq/run-queue [{:qn "a"} {:qn "b"} {:qn "c"}]
                                 {:clock       (constantly 0)
                                  :deadline-ms 1000
                                  :cancelled?  #(<= cancel-after @runs)
                                  :run-fn      (fn [row _]
                                                 (swap! runs inc)
                                                 (assoc (rq/row-base row) :status "ok"))})]
         (and (= expected-runs @runs)
              (= expected (mapv (juxt :rank :status :reason) out))))
    1  1 [[1 "ok" nil] [2 "skipped" "cancelled"] [3 "skipped" "cancelled"]]
    0  0 [[1 "skipped" "cancelled"] [2 "skipped" "cancelled"] [3 "skipped" "cancelled"]]
    99 3 [[1 "ok" nil] [2 "ok" nil] [3 "ok" nil]]))

(deftest timed-plan-row-bounds-and-isolates-a-port
  (testing "a port still blocked at the budget answers a timeout row"
    (let [gate (promise)]
      (try
        (is (= {:qn "a/hot" :status "timeout" :reason "deadline"}
               (select-keys (rq/timed-plan-row {:scope      "s"
                                                :formula-fn (fn [_] @gate)
                                                :plan-fn    (fn [_] ok-plan)}
                                               plannable-row 50)
                            [:qn :status :reason])))
        (finally (deliver gate preview)))))
  (testing "an Error thrown by a port is an error row and the next row still plans"
    (let [boom  (-> plannable-row
                    (assoc :qn "a/boom")
                    (assoc-in [:proposal :formula-smell :qn] "a/boom"))
          ports {:scope      "s"
                 :formula-fn (fn [{:keys [smell]}]
                               (if (re-find #"a/boom" smell) (throw (Error. "boom")) preview))
                 :plan-fn    (fn [_] ok-plan)}
          out   (rq/run-queue [boom plannable-row]
                              {:run-fn      (partial rq/timed-plan-row ports)
                               :clock       #(System/currentTimeMillis)
                               :deadline-ms 5000})]
      (is (= [["a/boom" "error" "refactor-queue/port-threw"]
              ["a/hot" "ok" nil]]
             (mapv (juxt :qn :status :reason) out))))))

(deftest an-interrupted-wait-keeps-the-interrupt-flag
  (let [gate (promise)]
    (try
      (.interrupt (Thread/currentThread))
      (let [row      (rq/timed-plan-row {:scope      "s"
                                         :formula-fn (fn [_] @gate)
                                         :plan-fn    (fn [_] ok-plan)}
                                        plannable-row 5000)
            flagged? (Thread/interrupted)]
        (is (= ["error" "refactor-queue/port-threw"] ((juxt :status :reason) row)))
        (is (true? flagged?) "the caller's interrupt survives the error row"))
      (finally
        (Thread/interrupted)
        (deliver gate preview)))))

(deftest select-rows-ranks-by-score-and-caps
  (let [rows [pointer-row plannable-row
              (assoc plannable-row :qn "a/warm" :score 30.0)]]
    (testing "score descending, capped"
      (is (= ["a/hot" "a/warm"] (mapv :qn (rq/select-rows rows 2 false)))))
    (testing "plannable keeps only rows with a formula smell"
      (is (= ["a/hot" "a/warm"] (mapv :qn (rq/select-rows rows 10 true)))))
    (testing "without it the pointer row stays in the queue"
      (is (= ["a/hot" "a/warm" "c/legacy"] (mapv :qn (rq/select-rows rows 10 false)))))))

(deftest registered-as-a-heavy-read
  (is (contains? @#'tools/handlers "refactor-queue"))
  (is (= :heavy (admission/lane-of "refactor-queue" {}))))
