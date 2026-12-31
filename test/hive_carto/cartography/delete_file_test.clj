;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.delete-file-test
  "Coverage for whole-file delete + index/tombstone reap (card 20260718200046).
   IO (store/kg/shell) is injected so the orchestrator is exercised without a
   live qdrant/Datahike."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.delete-file :as df]
            [hive-carto.cartography.vectordb-facade :as vdb]))

(def ^:private entries
  [{:id "a" :tags ["carto" "qn:demo.core/a" "file:/proj/src/demo/core.clj"]}
   {:id "b" :tags ["carto" "qn:demo.core/b" "file:/proj/src/demo/core.clj"]}
   {:id "c" :tags ["carto" "qn:other/c" "file:/proj/src/other.clj"]}])

(deftest file-entry-ids-selects-by-file-tag
  (is (= #{"a" "b"} (df/file-entry-ids entries "/proj/src/demo/core.clj")))
  (is (= #{"c"} (df/file-entry-ids entries "/proj/src/other.clj")))
  (testing "no match -> empty"
    (is (= #{} (df/file-entry-ids entries "/proj/src/nope.clj")))))

(deftest deletion-method-classifier
  (is (= :git-rm    (df/deletion-method {:git-repo? true  :tracked? true})))
  (is (= :fs-delete (df/deletion-method {:git-repo? true  :tracked? false})))
  (is (= :fs-delete (df/deletion-method {:git-repo? false :tracked? true}))))

(defn- stub-deps
  "Injectable deps that record calls into `calls` and report git state."
  [calls {:keys [git? tracked?]}]
  {:git-repo?     (fn [_] git?)
   :git-tracked?  (fn [_] tracked?)
   :git-rm!       (fn [f] (swap! calls conj [:git-rm f]) {:ok true})
   :fs-delete!    (fn [f] (swap! calls conj [:fs-delete f]) {:ok true})
   :query-entries (fn [_ _] entries)
   :delete-entries (fn [ids] (swap! calls conj [:delete-entries (set ids)])
                     {:requested (count ids) :deleted (count ids)})
   :retract-edges (fn [ids] (swap! calls conj [:retract-edges (set ids)]) {:retracted (count ids)})})

(deftest dry-run-is-default-and-touches-nothing
  (let [calls (atom [])
        out   (df/delete-file! {:file "/proj/src/demo/core.clj" :scope "demo"}
                               (stub-deps calls {:git? true :tracked? true}))]
    (is (:dry-run? out))
    (is (= 2 (get-in out [:entries :count])))
    (is (= :git-rm (:method out)))
    (is (empty? @calls) "no delete/retract side effects in preview")))

(deftest apply-git-tracked-reaps-index-and-git-rms
  (let [calls (atom [])
        out   (df/delete-file! {:file "/proj/src/demo/core.clj" :scope "demo" :i-mean-it true}
                               (stub-deps calls {:git? true :tracked? true}))
        kinds (set (map first @calls))]
    (is (false? (:dry-run? out)))
    (is (= :git-rm (:method out)))
    (is (contains? kinds :delete-entries))
    (is (contains? kinds :git-rm))
    (is (not (contains? kinds :fs-delete)))
    (is (= {:retracted 2} (:kg out)))
    (testing "edges retracted for exactly the file's entry ids"
      (is (some (fn [[k v]] (and (= k :retract-edges) (= v #{"a" "b"}))) @calls)))))

(deftest apply-untracked-uses-fs-delete
  (let [calls (atom [])
        out   (df/delete-file! {:file "/proj/src/demo/core.clj" :scope "demo" :i-mean-it true}
                               (stub-deps calls {:git? false :tracked? false}))
        kinds (set (map first @calls))]
    (is (= :fs-delete (:method out)))
    (is (contains? kinds :fs-delete))
    (is (not (contains? kinds :git-rm)))))

(deftest keep-on-disk-reaps-index-but-leaves-file
  (let [calls (atom [])
        out   (df/delete-file! {:file "/proj/src/demo/core.clj" :scope "demo"
                                :i-mean-it true :keep-on-disk true}
                               (stub-deps calls {:git? true :tracked? true}))
        kinds (set (map first @calls))]
    (is (= :keep-on-disk (get-in out [:disk :skipped])))
    (is (contains? kinds :delete-entries))
    (is (not (contains? kinds :git-rm)))
    (is (not (contains? kinds :fs-delete)))))

(deftest distinct-ids-is-total-over-collection-shapes
  (testing "id coercion accepts every shape a selector may hand it"
    (is (= [] (vdb/distinct-ids nil)))
    (is (= ["a" "b"] (sort (vdb/distinct-ids #{"a" "b"}))))
    (is (= ["a" "b"] (vdb/distinct-ids ["a" "a" "b"])))
    (is (= ["a" "b"] (vdb/distinct-ids (map identity ["a" "b" "a"]))))
    (testing "a single bare id is lifted, not iterated"
      (is (= ["a"] (vdb/distinct-ids "a"))))))

(deftest producer-consumer-seam-file-entry-ids-into-delete-entries
  (testing "the REAL selector output flows through the REAL consumer coercion"
    (let [ids (df/file-entry-ids entries "/proj/src/demo/core.clj")]
      (is (set? ids) "guard: file-entry-ids is contracted to return a set")
      (is (= ["a" "b"] (sort (vdb/distinct-ids ids)))
          "stub-deps in this ns are total over sets; the real consumer must be too"))))

(deftest delete-entry-ids-surfaces-the-store-cause
  (testing "a store-level throw reports its cause in DATA, not a bare :delete-failed"
    (with-redefs [vdb/delete-entries! (fn [_] (throw (ex-info "qdrant unreachable" {})))]
      (let [out     (#'df/delete-entry-ids* #{"a" "b"})
            failure (first (:failed out))]
        (is (= 2 (:requested out)))
        (is (zero? (:deleted out)))
        (is (= :delete-failed (:error failure)))
        (is (= "qdrant unreachable" (:message failure))
            "rescue parks the cause in metadata, which the MCP JSON boundary drops")))))
