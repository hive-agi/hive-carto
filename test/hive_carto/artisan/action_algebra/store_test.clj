;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store-test
  "Facets for the ActionLog store facade.

   `commit->entity` / `entity->commit` are the pure projection between an
   ActionCommit and its datahike row; the trifecta checks that the round trip
   is lossless for the columns the store owns. The rest of the facade runs
   against a fresh in-memory datahike store (the store's own test adapter,
   `make-mem-config`), pinned by a golden."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.artisan.action-algebra.log :as alog]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.test-support.contract-io :as cio]))

(defn- fresh-store! []
  (store/reset-for-test!)
  (store/set-db-path! (store/make-mem-config (str (java.util.UUID/randomUUID))))
  (store/ensure-conn!))

(use-fixtures :each
  (fn [t] (fresh-store!) (try (t) (finally (store/reset-for-test!)))))

(def ^:private gen-commit
  "ActionCommits as `log/make-commit` builds them, over small pools: snapshot
   contents (only raw-string-free values, so no blob store is needed to
   rehydrate), optional parents, scopes, worlds and post-images."
  (gen/fmap
   (fn [[id parent mparent scope snap post applied?]]
     (alog/make-commit (cond-> {:id id :parent-id parent :merge-parent-id mparent
                                :timestamp #inst "2026-01-01"
                                :applied? applied?
                                :snapshot snap
                                :action {:adt/type :Action :adt/variant :action/make-pure :qn "x/a"}
                                :conformal-delta {:impact #{}}}
                         scope (assoc :reproject-scope scope)
                         post  (assoc :post-images post))))
   (gen/tuple (gen/elements ["c1" "c2" "c3"])
              (gen/elements [nil "" "c0"])
              (gen/elements [nil "" "m0"])
              (gen/elements [nil "" "hive-carto"])
              (gen/elements [{} {"/a.clj" :hive-carto.carto-editing.patch-apply/absent}])
              (gen/elements [nil {"/a.clj" "h1"}])
              gen/boolean)))

(def ^:private none->nil
  "Empty-string ids are the store's root sentinel: they decode as nil."
  #(when (seq %) %))

;; THEOREM: entity->commit inverts commit->entity on every column the store
;; owns; empty-string sentinels decode to nil.
(hst/deftrifecta-from-schema entity-projection-round-trips
  store/commit->entity
  {:in  [:cat {:gen/gen (gen/fmap vector gen-commit)} [:map [:commit/id :string]]]
   :out (cio/out #'store/commit->entity)
   :rel (fn [[c] e]
          (let [back (store/entity->commit e)]
            (and (= (:commit/id c) (:commit/id back))
                 (= (none->nil (or (:commit/parent-id c) "")) (:commit/parent-id back))
                 (= (none->nil (or (:commit/merge-parent-id c) "")) (:commit/merge-parent-id back))
                 (= (none->nil (or (:commit/reproject-scope c) "")) (:commit/reproject-scope back))
                 (= (:commit/post-images c) (:commit/post-images back))
                 (= (:commit/action c) (:commit/action back))
                 (= (:commit/certificate c) (:commit/certificate back))
                 (= (:commit/snapshot c) (:commit/snapshot back))
                 (= (boolean (:commit/applied? c)) (:commit/applied? back)))))
   :num-tests 100})

(deftest entity->commit-of-a-row-without-id-is-nil
  (is (nil? (store/entity->commit nil)))
  (is (nil? (store/entity->commit {:commit/parent-id ""}))))

(deftest temporal-views-are-databases
  (store/append-commit! (alog/make-commit {:id "t1" :timestamp #inst "2026-01-01"}))
  (testing "as-of before the write sees nothing, since epoch sees the commit"
    (is (= #{} (store/query-as-of #inst "2000-01-01" '[:find ?id :where [_ :commit/id ?id]])))
    (is (= #{["t1"]} (store/query-since #inst "2000-01-01" '[:find ?id :where [_ :commit/id ?id]])))
    (is (= #{["t1"]} (store/query-history '[:find ?id :where [_ :commit/id ?id]])))
    (is (= {:commit/id "t1"} (store/pull-entity [:commit/id] [:commit/id "t1"])))))

(deftest-golden log-lifecycle
  "test/golden/action-algebra/store-log-lifecycle.edn"
  (let [snap {"/a.clj" "(ns a)" "/b.clj" "(ns a)"}
        pick #(select-keys % [:commit/id :commit/parent-id :commit/reverted?
                              :commit/reproject-scope :commit/snapshot])]
    (store/append-commit! (alog/make-commit {:id "g1" :timestamp #inst "2026-01-01"
                                             :snapshot snap :reproject-scope "s"}))
    (store/advance-head! nil "g1")
    (store/append-commit! (alog/make-commit {:id "g2" :parent-id "g1"
                                             :timestamp #inst "2026-01-02"}))
    (store/advance-head! "g1" "g2")
    (store/mark-reverted! "g1" true)
    (let [owed (store/commits-owing-reprojection)]
      (store/clear-reproject-scope! "g1")
      {:log        (mapv pick (store/load-log))
       :head       (:commit/id (store/head-commit))
       :refs       (store/list-refs)
       :owed       owed
       :owed-after (store/commits-owing-reprojection)
       :ref-exists [(store/ref-exists? "HEAD") (store/ref-exists? "nope")]
       :metrics    (store/dedup-metrics)})))

(deftest a-late-write-to-an-unknown-commit-mints-no-ghost
  ;; CARTO-BATCH-WRITE flake (card 1539b7bd): a post-write pass that outlived
  ;; its store cleared its commit's owed marker in the NEXT store. The upsert
  ;; by :commit/id minted a ghost commit there, and load-log counted it.
  (testing "an id this store never held is left alone"
    (is (= "ghost" (store/clear-reproject-scope! "ghost")))
    (is (nil? (store/mark-reverted! "ghost-2" true)))
    (is (= [] (store/load-log)))
    (is (nil? (store/load-commit "ghost"))))
  (testing "a stored commit is still updated"
    (store/append-commit! (alog/make-commit {:id "real" :timestamp #inst "2026-01-01"
                                             :reproject-scope "s"}))
    (store/clear-reproject-scope! "real")
    (store/mark-reverted! "real" true)
    (is (= [{:commit/id "real" :commit/reverted? true :commit/reproject-scope nil}]
           (mapv #(select-keys % [:commit/id :commit/reverted? :commit/reproject-scope])
                 (store/load-log))))))

(deftest advance-head-is-a-compare-and-swap
  (store/append-commit! (alog/make-commit {:id "h1" :timestamp #inst "2026-01-01"}))
  (store/advance-head! nil "h1")
  (is (thrown? Exception (store/advance-head! "not-the-head" "x")))
  (is (= "h1" (store/ref-commit-id "HEAD")))
  (is (nil? (store/delete-ref! "HEAD")))
  (is (nil? (store/head-commit))))

(deftest lifecycle-fns-answer-their-contracts
  (is (some? (store/norms-resource)))
  (is (some? (store/reset-store!)) "reopen returns the connection")
  (is (thrown? Exception (store/set-db-path! "elsewhere")) "path is fixed once open")
  (is (thrown? Exception (store/delete-database! :no)) "destruction needs :i-mean-it")
  (is (= 42 (store/with-history-lock* (constantly 42))))
  (is (nil? (store/close!)))
  (is (string? (store/reset-for-test!))))
