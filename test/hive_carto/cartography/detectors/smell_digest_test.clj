;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.smell-digest-test
  "The :smell-digest per-file join over hand-made sibling rows."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.smell-digest :as digest]
            [hive-carto.cartography.handlers.detectors :as handler]))

(def ^:private rows-by-smell
  {:hotspot     [{:qn "a/hot" :file "/r/src/a.clj" :line 10 :confidence 0.9 :score 60.0
                  :proposal {:command "carto action_plan verb=extract-stage"
                             :hint    "Lift the deepest branch."}}]
   :inline-cand [{:qn "a/tiny" :file "/r/src/a.clj" :line 3 :confidence 0.9
                  :caller-qn "a/hot" :caller-count 1}]
   :move-cand   [{:qn "b/misplaced" :file "/r/src/b.clj" :line 7 :confidence 0.85
                  :suggested-target-ns "a"}]
   :struct-dup  [{:qn "a/f1" :file "/r/src/a.clj" :line 20 :confidence 0.55
                  :duplicates ["b/f2"] :cluster-size 2
                  :duplicate-rows [{:qn "a/f1" :file "/r/src/a.clj" :line 20}
                                   {:qn "b/f2" :file "/r/src/b.clj" :line 30}]}]
   :case-ladder [{:qn "b/dispatch" :file "/r/src/b.clj" :line 40 :confidence 0.8}]
   :dead-code   [{:qn "a/unused" :file "/r/src/a.clj" :line 50 :confidence 0.7}
                 {:qn "a-test/helper" :file "/r/test/a_test.clj" :line 5 :confidence 0.7}]
   :api-bloat   [{:qn "a/internal" :file "/r/src/a.clj" :line 60 :confidence 0.9}
                 {:qn "nofile/x" :confidence 0.9}]})

(defn- by-file [rows] (into {} (map (juxt :file identity)) rows))

(deftest registers-itself
  (let [entry (detectors/get-detector :smell-digest)]
    (is (= "smell-digest" (:name entry)))
    (is (var? (:run-fn entry)))
    (is (fn? @(:run-fn entry)))))

(deftest one-row-per-file
  (let [rows (digest/digest rows-by-smell {})
        by   (by-file rows)
        a    (by "/r/src/a.clj")
        b    (by "/r/src/b.clj")]
    (testing "test files and file-less rows are dropped"
      (is (= #{"/r/src/a.clj" "/r/src/b.clj"} (set (keys by)))))
    (testing "row coordinates"
      (is (= "a/__file__" (:qn a)))
      (is (= 1 (:line a))))
    (testing "counts per smell; a struct-dup cluster counts in each member's file"
      (is (= {:hotspot 1 :inline-cand 1 :struct-dup 1 :dead-code 1 :api-bloat 1}
             (:counts a)))
      (is (= {:move-cand 1 :struct-dup 1 :case-ladder 1} (:counts b))))
    (testing "score = sum of weight x confidence; confidence = strongest finding"
      (is (< (Math/abs (- (+ (* 3.0 0.9) (* 1.0 0.9) (* 2.0 0.55) (* 1.0 0.7) (* 0.5 0.9))
                          (:score a)))
             1e-9))
      (is (= 0.9 (:confidence a))))
    (testing "proposals ordered strongest first"
      (is (= [:hotspot :struct-dup :inline-cand :dead-code :api-bloat]
             (mapv :smell (:proposals a))))
      (is (= [:case-ladder :move-cand :struct-dup] (mapv :smell (:proposals b)))))
    (testing "each proposal names the command that fixes it"
      (let [p (into {} (map (juxt :smell identity)) (concat (:proposals a) (:proposals b)))]
        (is (= "carto action_plan verb=extract-stage" (get-in p [:hotspot :command])))
        (is (re-find #"verb=inline-form" (get-in p [:inline-cand :command])))
        (is (re-find #"carto_move_forms.*target-ns=a" (get-in p [:move-cand :command])))
        (is (= "carto extract-helper" (get-in p [:struct-dup :command])))
        (is (re-find #"smell=closed-dispatch" (get-in p [:case-ladder :command])))
        (is (re-find #"carto_refs.*delete-form" (get-in p [:dead-code :command])))
        (is (re-find #"defn-" (get-in p [:api-bloat :command])))
        (is (every? #(every? % [:smell :qn :line :command :hint])
                    (concat (:proposals a) (:proposals b))))))
    (testing "a struct-dup member points at the other members"
      (is (re-find #"a/f1" (:hint (first (filter #(= :struct-dup (:smell %))
                                                 (:proposals b))))))
      (is (= "b/f2" (:qn (first (filter #(= :struct-dup (:smell %)) (:proposals b)))))))
    (testing "strongest finding per smell"
      (is (= "a/hot" (get-in a [:strongest :hotspot :qn]))))))

(deftest tests-kept-on-request
  (is (contains? (by-file (digest/digest rows-by-smell {:include-tests true}))
                 "/r/test/a_test.clj")))

(deftest empty-input
  (is (= [] (digest/digest {} {}))))

(deftest run-fn-blank-scope
  (is (= [] (digest/run-fn {})))
  (is (= [] (digest/run-fn {:scope "  "}))))

(deftest rank-rows-orders-files
  (let [{:keys [rows]} (handler/rank-rows (digest/digest rows-by-smell {}) 0.0 10)]
    (is (= ["a/__file__" "b/__file__"] (mapv :qn rows)))))
