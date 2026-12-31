(ns hive-carto.cartography.handlers.multi.project-test
  "Payload projection: what :select narrows, and what it must NOT narrow."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.multi.project :as project]))

(def ^:private payload
  {:count 2
   :results [{:qn "a/b" :line 10} {:qn "c/d" :line 20}]
   :nil-valued nil})

(deftest select-paths-keys-by-the-path-the-caller-wrote
  (is (= {:result {"count" 2 "results.0.qn" "a/b"}}
         (project/select-paths payload ["count" "results.0.qn"]))))

(deftest a-path-that-misses-is-named-not-nulled
  (let [{:keys [result missed]} (project/select-paths payload ["count" "nope" "results.9.qn"])]
    (is (= {"count" 2} result))
    (is (= ["nope" "results.9.qn"] missed))
    (is (not (contains? result "nope")) "an absent key is omitted, never reported as nil")))

(deftest a-star-segment-fans-out-over-a-sequential
  (testing "results.*.qn collects the qn of every element"
    (is (= {:result {"results.*.qn" ["a/b" "c/d"]}}
           (project/select-paths payload ["results.*.qn"]))))
  (testing "an element missing the remainder is omitted, never nulled"
    (is (= {:result {"results.*.nope" []}}
           (project/select-paths payload ["results.*.nope"]))))
  (testing "a prefix that misses reports the whole path as missed"
    (is (= {:result {} :missed ["nope.*.qn"]}
           (project/select-paths payload ["nope.*.qn"]))))
  (testing "* over a non-sequential is a miss"
    (is (= ["count.*"] (:missed (project/select-paths payload ["count.*"])))))
  (testing "a trailing * selects the elements themselves; * nests"
    (is (= [{:qn "a/b" :line 10} {:qn "c/d" :line 20}]
           (get-in (project/select-paths payload ["results.*"]) [:result "results.*"])))
    (is (= [[1 2] [3]]
           (get-in (project/select-paths {:xs [{:ys [{:v 1} {:v 2}]} {:ys [{:v 3}]}]}
                                         ["xs.*.ys.*.v"])
                   [:result "xs.*.ys.*.v"]))))
  (testing "a path without * keeps the single-valued ref grammar"
    (is (= {:result {"results.1.line" 20}}
           (project/select-paths payload ["results.1.line"])))))

(deftest a-present-nil-is-selected-not-missed
  (let [{:keys [result missed]} (project/select-paths payload ["nil-valued"])]
    (is (= {"nil-valued" nil} result))
    (is (nil? missed))))

(deftest apply-select-narrows-a-successful-row
  (let [row (project/apply-select {:i 0 :command "x" :ok? true
                                   :result payload :select ["count"]})]
    (is (= {"count" 2} (:result row)))
    (is (= ["count"] (:selected row)))
    (is (not (contains? row :select)) ":select is an instruction, not a finding")))

(deftest a-single-string-is-one-path
  (is (= {"count" 2}
         (:result (project/apply-select {:i 0 :command "x" :ok? true
                                         :result payload :select "count"})))))

(deftest a-row-without-select-passes-through-untouched
  (let [row {:i 0 :command "x" :ok? true :result payload}]
    (is (= row (project/apply-select row)))))

(deftest a-FAILED-row-is-never-projected
  (testing "its payload is the diagnostic, and projecting it away would hide the reason"
    (let [row (project/apply-select {:i 0 :command "x" :ok? false
                                     :result {:error "no such form"}
                                     :select ["count"]})]
      (is (= {:error "no such form"} (:result row)))
      (is (nil? (:selected row)))
      (is (not (contains? row :select))))))

(deftest an-empty-or-junk-select-narrows-nothing
  (doseq [s [[] "" nil ["" ""] 42]]
    (let [row (project/apply-select {:i 0 :command "x" :ok? true
                                     :result payload :select s})]
      (is (= payload (:result row)) (pr-str s)))))

(deftest a-stringified-select-is-decoded-not-read-as-one-path
  (testing "the shape a transport that stringifies the param actually delivers"
    (is (= {"count" 2}
           (:result (project/apply-select {:i 0 :command "x" :ok? true
                                           :result payload
                                           :select "[\"count\"]"}))))
    (is (= {"count" 2 "results.0.qn" "a/b"}
           (:result (project/apply-select {:i 0 :command "x" :ok? true
                                           :result payload
                                           :select "[\"count\" \"results.0.qn\"]"})))))
  (testing "a string that is not a collection literal stays exactly one path"
    (is (= {"count" 2}
           (:result (project/apply-select {:i 0 :command "x" :ok? true
                                           :result payload :select "count"}))))))
