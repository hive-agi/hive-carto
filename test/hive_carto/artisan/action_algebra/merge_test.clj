;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.action-algebra.merge-test
  "CARTO-RBT-A0 — pure structural-merge preview over the ActionLog DAG.
   A literal commit vector exercises the whole calculation; no IO, no store."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.action-algebra.merge :as m]
            [hive-carto.artisan.action-algebra.log :as log]
            [hive-carto.artisan.carto.kernel.patch :as patch]))

(defn- rp [qn body]
  (patch/carto-patch :patch/replace-form {:qn qn :new-body body}))

(defn- root []
  (log/make-commit {:id "r" :parent-id nil :patch patch/empty-patch}))

(defn- commit [id parent qn body]
  (log/make-commit {:id id :parent-id parent :patch (rp qn body)}))

(defn- variants [p] (mapv :adt/variant (patch/flatten-patch p)))
(defn- qns [p] (mapv :qn (patch/flatten-patch p)))

(deftest auto-merge-disjoint-resources
  (testing "two refactors on different qns auto-merge (disjoint anchors commute)"
    (let [commits [(root)
                   (commit "a1" "r" "foo/g" "(defn g [] 2)")
                   (commit "b1" "r" "foo/h" "(defn h [] 9)")]
          res (m/plan-merge commits "a1" "b1")]
      (is (= :auto (:status res)))
      (is (= "r" (:base res)))
      (is (= [:patch/replace-form :patch/replace-form] (variants (:merged-patch res))))
      (is (= #{"foo/g" "foo/h"} (set (qns (:merged-patch res))))))))

(deftest conflict-same-qn-different-body
  (testing "two refactors replacing the SAME qn with different bodies conflict"
    (let [commits [(root)
                   (commit "a1" "r" "foo/g" "(defn g [] 2)")
                   (commit "b1" "r" "foo/g" "(defn g [] 3)")]
          res (m/plan-merge commits "a1" "b1")]
      (is (= :conflict (:status res)))
      (is (= [:replace-replace] (mapv :type (:conflicts res))))
      (is (= "foo/g" (get-in (first (:conflicts res)) [:anchor :qn]))))))

(deftest fast-forward-when-one-tip-is-ancestor
  (testing "a-tip ancestor of b-tip => base = a-tip, a contributes nothing"
    (let [commits [(root)
                   (commit "a1" "r"  "foo/g" "(defn g [] 2)")
                   (commit "a2" "a1" "foo/k" "(defn k [] 1)")]
          res (m/plan-merge commits "a1" "a2")]
      (is (= :auto (:status res)))
      (is (= "a1" (:base res)))
      (is (= ["foo/k"] (qns (:merged-patch res)))))))

(deftest identical-edits-do-not-conflict
  (testing "same qn, SAME body: no :replace-replace fires (detector requires not= body)"
    (let [commits [(root)
                   (commit "a1" "r" "foo/g" "(defn g [] 2)")
                   (commit "b1" "r" "foo/g" "(defn g [] 2)")]
          res (m/plan-merge commits "a1" "b1")]
      (is (= :auto (:status res))))))

(deftest unknown-tip-is-reported
  (let [commits [(root) (commit "a1" "r" "foo/g" "(defn g [] 2)")]]
    (is (= {:status :unknown-tip :tip "nope"} (m/plan-merge commits "a1" "nope")))
    (is (= {:status :unknown-tip :tip "nope"} (m/plan-merge commits "nope" "a1")))))

(deftest disjoint-roots-have-no-merge-base
  (let [commits [(log/make-commit {:id "x" :parent-id nil :patch patch/empty-patch})
                 (log/make-commit {:id "y" :parent-id nil :patch patch/empty-patch})]]
    (is (= :disjoint-roots (:status (m/plan-merge commits "x" "y"))))))

(deftest auto-and-conflict-echo-tips
  (testing ":auto and :conflict results echo :a-tip/:b-tip so A2b can map target->source"
    (let [commits [(root)
                   (commit "a1" "r" "foo/g" "(defn g [] 2)")
                   (commit "b1" "r" "foo/h" "(defn h [] 9)")
                   (commit "b2" "r" "foo/g" "(defn g [] 3)")]
          auto (m/plan-merge commits "a1" "b1")
          conf (m/plan-merge commits "a1" "b2")]
      (is (= :auto (:status auto)))
      (is (= "a1" (:a-tip auto)))
      (is (= "b1" (:b-tip auto)))
      (is (= :conflict (:status conf)))
      (is (= "a1" (:a-tip conf)))
      (is (= "b2" (:b-tip conf))))))