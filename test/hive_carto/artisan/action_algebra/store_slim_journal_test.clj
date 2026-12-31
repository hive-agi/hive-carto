;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store-slim-journal-test
  "Card [CWF-3] 20261217155746-299de49d: the journal transact no longer
   re-sends blob rows the log already stores, and a commit whose snapshot
   names only stored blobs still loads and undoes to the same bytes."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.action-algebra.store :as store]))

(defn- commit [id parent snapshot]
  {:commit/id id :commit/parent-id parent :commit/applied? true
   :commit/action {:adt/type :t} :commit/patch {:ops []}
   :commit/snapshot snapshot})

(deftest a-commit-over-stored-blobs-round-trips
  (store/reset-for-test!)
  (store/set-db-path! (store/make-mem-config (str (random-uuid))))
  (try
    (let [snap {"/x.clj" "(ns x)\n" "/y.clj" "(ns y)\n"}]
      (store/append-commit! (commit "c1" nil snap))
      (let [blob-count #(count (store/query '[:find ?b :where [?b :blob/hash _]]))
            before     (blob-count)]
        (store/append-commit! (commit "c2" "c1" (assoc snap "/z.clj" "(ns z)\n")))
        (testing "only the new body adds a blob row"
          (is (= (inc before) (blob-count))))
        (testing "the second commit rehydrates every body, stored ones included"
          (is (= (assoc snap "/z.clj" "(ns z)\n")
                 (:commit/snapshot (store/load-commit "c2")))))
        (testing "the first commit (the undo target) is unchanged"
          (is (= snap (:commit/snapshot (store/load-commit "c1")))))))
    (finally (store/reset-for-test!))))
