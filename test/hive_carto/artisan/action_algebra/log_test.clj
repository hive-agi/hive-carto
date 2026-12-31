;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.log-test
  "ActionLog — pure DAG traversal + the selective-revert commute gate."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.carto-editing.patch :as patch]))

(defn- rf [qn file] (patch/carto-patch :patch/replace-form {:qn qn :file file :new-body "x"}))

(defn- sample
  "Linear log: c1(touches x/a) <- c2(x/b) <- c3(x/a)."
  []
  [(alog/make-commit {:id "c1" :parent-id nil  :timestamp #inst "2026-01-01" :patch (rf "x/a" "/a.clj")})
   (alog/make-commit {:id "c2" :parent-id "c1" :timestamp #inst "2026-01-02" :patch (rf "x/b" "/b.clj")})
   (alog/make-commit {:id "c3" :parent-id "c2" :timestamp #inst "2026-01-03" :patch (rf "x/a" "/a.clj")})])

(deftest make-commit-defaults
  (let [c (alog/make-commit {:id "c"})]
    (is (= "c" (:commit/id c)))
    (is (true? (:commit/applied? c)))
    (is (false? (:commit/reverted? c)))
    (is (nil? (:commit/merge-parent-id c)) "ordinary commit has no second parent")
    (is (= {} (:commit/snapshot c)))))

(deftest make-commit-verification-default
  (is (nil? (:commit/verification (alog/make-commit {:id "c"}))) "no verdict by default (B0b)"))

(deftest path-children-ancestry
  (let [cs (sample)]
    (is (= ["c3" "c2" "c1"] (mapv :commit/id (alog/path-to-root cs "c3"))))
    (is (= [] (alog/path-to-root cs "absent")))
    (is (= ["c2"] (mapv :commit/id (alog/children-of cs "c1"))))
    (is (= [] (alog/children-of cs "c3")))
    (is (= ["c2" "c1"] (mapv :commit/id (alog/ancestors-of cs "c3"))))
    (is (= ["c2" "c3"] (sort (mapv :commit/id (alog/descendants-of cs "c1")))))))

(deftest commits-after-and-on-branch
  (let [cs (sample)]
    (is (= ["c3" "c2"] (mapv :commit/id (alog/commits-after cs "c3" "c1"))))
    (is (= [] (alog/commits-after cs "c3" "absent")))
    (is (alog/on-branch? cs "c3" "c1"))
    (is (not (alog/on-branch? cs "c3" "absent")))))

(deftest selective-revert-gate
  (let [cs (sample)]
    (testing "reverting c1 is blocked by c3 — both touch x/a"
      (is (= ["c3"] (alog/revert-blockers cs "c3" "c1")))
      (is (not (alog/commutes-with-later? cs "c3" "c1"))))
    (testing "reverting c2 is safe — x/b is disjoint from the later x/a edit"
      (is (= [] (alog/revert-blockers cs "c3" "c2")))
      (is (alog/commutes-with-later? cs "c3" "c2")))))