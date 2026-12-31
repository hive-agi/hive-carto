(ns hive-carto.cartography.handlers.multi-ops-test
  "The batch boundary end to end, over a recording dispatcher: what a caller
   sends, what actually got dispatched, and what comes back on the wire."
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.handlers.multi-ops :as multi-ops]
            [hive-carto.cartography.handlers.multi.fake :as fake]
            [hive-carto.cartography.handlers.multi.op :as op]
            [hive-carto.cartography.handlers.multi.ports :as ports]
            [hive-carto.cartography.handlers.multi.schema :as schema]
            [hive-carto.cartography.handlers.multi.pipeline :as pipeline]))

(defn- run [log opts params]
  (fake/payload (multi-ops/run (fake/dispatcher log opts) params)))

;; =============================================================================
;; The adapter
;; =============================================================================

(deftest the-three-fn-map-is-accepted-wherever-the-port-is
  (let [log (atom [])
        res (fake/payload
             (multi-ops/run {:dispatch  (fn [p] (swap! log conj p)
                                          {:type "text" :text "{\"ok\":true}"})
                             :resolve   fake/known
                             :mutating? fake/mutating}
                            {:ops ["patterns-list"]}))]
    (is (= 1 (:ok res)))
    (is (= 1 (count @log)))))

(deftest fn-dispatcher-satisfies-the-port
  (is (satisfies? ports/ICommandDispatcher
                  (multi-ops/fn-dispatcher {:dispatch identity
                                            :resolve identity
                                            :mutating? (constantly false)}))))

;; =============================================================================
;; Happy path
;; =============================================================================

(deftest a-batch-dispatches-every-op-in-order
  (let [log (atom [])
        res (run log {} {:ops [{:command "read-form" :qn "a/b"} "patterns-list"]})]
    (is (= 2 (:count res)))
    (is (= 2 (:ok res)))
    (is (= 0 (:failed res)))
    (is (= ["read-form" "patterns-list"] (fake/ops log))
        "the dispatcher was really called, twice, in op order")
    (is (= [0 1] (mapv :i (:results res))))
    (is (= "sequential" (:strategy res)))))

(deftest a-report-conforms-to-its-schema
  (let [log    (atom [])
        report (:ok (pipeline/run (fake/dispatcher log)
                                  {:ops ["patterns-list" "patterns-list"]}))]
    (is (schema/batch-report? report))))

(deftest shared-defaults-reach-every-op-and-an-op-may-override
  (let [log (atom [])
        res (run log {} {:scope "shared-scope"
                         :ops   [{:command "read-form" :qn "a/b"}
                                 {:command "patterns-list" :scope "own-scope"}]})]
    (is (= ["shared-scope" "own-scope"] (mapv :scope @log)))
    (is (= ["scope"] (:shared res)))))

(deftest an-op-id-is-echoed-back-and-a-missing-one-is-absent
  (let [log (atom [])
        res (run log {} {:ops [{:command "patterns-list" :id "first"}
                               "patterns-list"]})
        [a b] (:results res)]
    (is (= "first" (:id a)))
    (is (not (contains? b :id)) "a row never carries a null id")))

;; =============================================================================
;; Refusals of the batch as a whole
;; =============================================================================

(deftest an-unknown-command-aborts-the-batch-without-dispatching
  (let [log (atom [])
        res (run log {} {:ops [{:command "read-form" :qn "a/b"} {:command "nope"}]})]
    (is (:error res))
    (is (= "multi/unknown-command" (:category res)))
    (is (= [] @log) "no op may run when one of them cannot be resolved")))

(deftest a-nested-multi-is-refused
  (let [log (atom [])
        res (run log {} {:ops [{:command "multi" :ops []}]})]
    (is (= "multi/nested" (:category res)))
    (is (= [] @log))))

(deftest an-empty-batch-is-refused-with-usage
  (let [log (atom [])
        res (run log {} {:ops []})]
    (is (= "multi/bad-ops" (:category res)))
    (is (string? (:usage res)))))

(deftest the-op-cap-is-enforced
  (let [log (atom [])
        res (run log {} {:ops (vec (repeat (inc op/max-ops) "patterns-list"))})]
    (is (= "multi/too-many-ops" (:category res)))
    (is (= op/max-ops (:max-ops res)))
    (is (= [] @log))))

;; =============================================================================
;; Per-op isolation
;; =============================================================================

(deftest an-op-failure-is-isolated-and-counted
  (let [log (atom [])
        res (run log {:reply {"read-form" {:error "no such form"}}}
                 {:ops [{:command "read-form" :qn "a/b"} "patterns-list"]})]
    (is (= 1 (:failed res)))
    (is (= 1 (:ok res)))
    (is (= [false true] (mapv :ok? (:results res))))
    (is (= 2 (count @log)) "the op after a failure still runs")
    (is (string? (:hint res)))))

(deftest stop-on-error-halts-and-says-how-many-did-not-run
  (let [log (atom [])
        res (run log {:reply {"read-form" {:error "no such form"}}}
                 {:stop-on-error? true
                  :ops [{:command "read-form" :qn "a/b"} "patterns-list" "patterns-list"]})]
    (is (= 0 (:stopped-after res)))
    (is (= 2 (:not-run res)))
    (is (= 1 (count @log)))))

(deftest a-throwing-handler-becomes-one-failed-row
  (let [log (atom [])
        res (run log {:throw-on #{"read-form"}}
                 {:ops [{:command "read-form" :qn "a/b"} "patterns-list"]})]
    (is (= 1 (:failed res)))
    (is (= 1 (:ok res)))
    (is (= 2 (count @log)))))

;; =============================================================================
;; Refs
;; =============================================================================

(deftest a-ref-carries-an-earlier-payload-into-a-later-op
  (let [log (atom [])
        res (run log {:reply {"carto_search" {:results [{:qn "found/one"}]}}}
                 {:ops [{:command "carto_search"}
                        {:command "read-form" :qn "$ref:$0.results.0.qn"}]})]
    (is (= 2 (:ok res)))
    (is (= "found/one" (:qn (second @log)))
        "the second dispatch received the value the first op produced")))

(deftest an-unresolvable-ref-fails-only-its-own-op
  (let [log (atom [])
        res (run log {:reply {"carto_search" {:results []}}}
                 {:ops [{:command "carto_search"}
                        {:command "read-form" :qn "$ref:$0.results.0.qn"}
                        "patterns-list"]})]
    (is (= 1 (:failed res)))
    (is (= 2 (:ok res)))
    (is (= 2 (count @log)) "the failing op is never dispatched, its neighbours are")))

;; =============================================================================
;; Strategy at the boundary
;; =============================================================================

(deftest parallel-is-refused-loudly-and-the-batch-still-runs
  (let [log (atom [])
        res (run log {} {:parallel? true :scope "s"
                         :ops [{:command "write-form" :qn "a/b" :new-body "1"}]})]
    (is (false? (:parallel? res)))
    (is (= "sequential" (:strategy res)))
    (is (string? (:parallel-refused res)))
    (is (= 1 (count @log)) "refusing parallel still RUNS the batch, sequentially")))

(deftest a-read-only-batch-runs-in-parallel
  (let [log (atom [])
        res (run log {} {:parallel? true
                         :ops ["patterns-list" "patterns-list" "patterns-list"]})]
    (is (nil? (:parallel-refused res)))
    (is (= "parallel" (:strategy res)))
    (is (= 3 (:ok res)))
    (is (= 3 (count @log)))))

(deftest select-narrows-the-report-but-never-what-a-ref-can-read
  (let [log (atom [])
        res (run log {:reply {"carto_search" {:count 1 :results [{:qn "found/one" :line 7}]}}}
                 {:select ["count"]
                  :ops    [{:command "carto_search"}
                           {:command "read-form" :qn "$ref:$0.results.0.qn"}]})]
    (is (= {:count 1} (:result (first (:results res))))
        "the row reports only the selected path")
    (is (= "found/one" (:qn (second @log)))
        "and the ref still resolved against the FULL payload of that same op")))

(deftest select-is-a-shared-default-an-op-may-override
  (let [log (atom [])
        res (run log {:reply {"carto_search"  {:count 1 :results []}
                              "patterns-list" {:count 9 :patterns []}}}
                 {:select ["count"]
                  :ops    [{:command "carto_search"}
                           {:command "patterns-list" :select ["patterns"]}]})
        [a b] (:results res)]
    (is (= {:count 1} (:result a)))
    (is (= {:patterns []} (:result b)))))

(deftest select-never-reaches-the-handler
  (let [log (atom [])]
    (run log {} {:select ["count"] :ops [{:command "patterns-list"}]})
    (is (not (contains? (first @log) :select))
        "a command with a closed param schema would refuse an unknown key")))
