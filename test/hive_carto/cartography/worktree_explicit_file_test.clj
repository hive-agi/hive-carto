;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.worktree-explicit-file-test
  "Regression for an earlier bug report: write-form with :scope =
   a fresh worktree PATH and :file = that worktree's copy, while only the
   parent checkout is indexed, was refused because the qn resolved through
   the parent's row. The resolver now answers the worktree's copy; this pins
   the exact shape the friction reported (path scope + explicit :file),
   which the sibling worktree-write-target-test does not."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.form-ops :as form-ops]
            [hive-carto.cartography.worktree-write-target-test :as wt-fx]))

(deftest explicit-file-in-a-worktree-path-scope-targets-the-worktree
  (let [fixture        @#'wt-fx/fixture
        with-index     @#'wt-fx/with-parent-index
        qn             @#'wt-fx/qn
        rel            @#'wt-fx/rel
        {:keys [main wt] :as fx} (fixture)]
    (with-index fx
      (fn []
        (let [res (json/read-str
                   (:text (form-ops/handle-semantic-write-form
                           {:qn qn :scope wt :file (str wt "/" rel)
                            :new-body "(defn greet [x] (str \"hi \" x))"
                            :preview? true}))
                   :key-fn keyword)]
          (testing "not refused for lying outside the worktree"
            (is (nil? (:error res)) (pr-str res)))
          (testing "the target is the worktree's copy, never the main checkout's"
            (is (= (str wt "/" rel) (:file res)))
            (is (not= (str main "/" rel) (:file res)))))))))

(deftest explicit-file-wins-over-indexed-file-inside-checkout
  (let [fixture @#'wt-fx/fixture
        with-index @#'wt-fx/with-parent-index
        qn @#'wt-fx/qn
        rel @#'wt-fx/rel
        {:keys [main] :as fx} (fixture)
        chosen (str main "/src/demo/alternate.clj")]
    (spit chosen (str "(ns demo.core)\n\n;; extra line\n"
                      "(defn greet [x] (str \"hello \" x))\n"))
    (with-index fx
      (fn []
        (let [res (json/read-str
                   (:text (form-ops/handle-semantic-write-form
                           {:qn qn :scope main :file chosen
                            :new-body "(defn greet [x] (str \"hi \" x))"
                            :preview? true}))
                   :key-fn keyword)]
          (is (nil? (:error res)) (pr-str res))
          (is (= chosen (:file res)))
          (is (= "indexed" (:mode res)))
          (is (some? (get-in res [:kg-plan-summary :tx-id])))
          (is (= [4 4] (:replaced-lines res))))))))

(deftest matching-indexed-file-stays-indexed
  (let [fixture @#'wt-fx/fixture
        with-index @#'wt-fx/with-parent-index
        qn @#'wt-fx/qn
        rel @#'wt-fx/rel
        {:keys [main] :as fx} (fixture)]
    (with-index fx
      (fn []
        (let [res (json/read-str
                   (:text (form-ops/handle-semantic-write-form
                           {:qn qn :scope main :file (str main "/" rel)
                            :new-body "(defn greet [x] (str \"hi \" x))"
                            :preview? true}))
                   :key-fn keyword)]
          (is (nil? (:error res)) (pr-str res))
          (is (= "indexed" (:mode res))))))))

(deftest different-file-without-form-is-refused
  (let [fixture @#'wt-fx/fixture
        with-index @#'wt-fx/with-parent-index
        qn @#'wt-fx/qn
        {:keys [main] :as fx} (fixture)
        chosen (str main "/src/demo/alternate.clj")]
    (spit chosen "(ns demo.core)\n(def other 1)\n")
    (with-index fx
      (fn []
        (let [res (json/read-str
                   (:text (form-ops/handle-semantic-write-form
                           {:qn qn :scope main :file chosen
                            :new-body "(defn greet [x] x)" :preview? true}))
                   :key-fn keyword)]
          (is (re-find #"refused \(data-safety\)" (str (:error res)))))))))
