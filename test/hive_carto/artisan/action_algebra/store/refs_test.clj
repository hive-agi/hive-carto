;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store.refs-test
  "Facets for named refs over the ActionLog.

   Every refs fn takes the store's `query-fn` / `transact-fn` port. The port
   injected here is a fresh in-memory datahike store (the adapter the store
   itself uses) into which a generated write history is replayed, so the
   facets check ref semantics against real upsert/retract behaviour and
   compare it with a pure model of what the docstrings promise."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.artisan.action-algebra.store :as store]
            [hive-carto.artisan.action-algebra.store.refs :as refs]
            [hive-carto.test-support.contract-io :as cio]))

(defn- fresh-store! []
  (store/reset-for-test!)
  (store/set-db-path! (store/make-mem-config (str (java.util.UUID/randomUUID))))
  (store/ensure-conn!))

(use-fixtures :each
  (fn [t] (fresh-store!) (try (t) (finally (store/reset-for-test!)))))

(def ^:private gen-name (gen/elements ["HEAD" "main" "topic"]))
(def ^:private gen-cid (gen/elements [nil "" "c1" "c2"]))

(def ^:private gen-ops
  "A short history of ref writes and deletes over a small name pool."
  (gen/vector (gen/one-of [(gen/tuple (gen/return :set) gen-name gen-cid)
                           (gen/tuple (gen/return :del) gen-name)])
              0 6))

(defn- model
  "What the docstrings promise after `ops`: {name -> commit-id|nil}; a
   nil/empty id is an unborn ref, a delete removes the ref."
  [ops]
  (reduce (fn [m [op n cid]]
            (case op
              :set (assoc m n (when (seq cid) cid))
              :del (dissoc m n)))
          {} ops))

(defn- replayed-query
  "A `query-fn` port over a fresh store into which `ops` were replayed
   through the refs write ports. Replays on every call, so it is valid no
   matter which other store a previous case left behind."
  [ops]
  (with-meta
    (fn [& args]
      (fresh-store!)
      (doseq [[op n cid] ops]
        (case op
          :set (refs/set-ref! store/transact! n cid)
          :del (refs/delete-ref! store/transact! n)))
      (apply store/query args))
    {:ops ops}))

;; THEOREM: list-refs agrees with the model: last write wins, a nil/empty id
;; is an unborn ref (nil), and a delete removes the ref.
(hst/deftrifecta-from-schema list-refs-matches-the-write-history
  refs/list-refs
  {:in  [:cat {:gen/gen (gen/fmap (fn [ops] [(replayed-query ops)]) gen-ops)} ifn?]
   :out (cio/out #'refs/list-refs)
   :rel (fn [[qf] out] (= out (model (:ops (meta qf)))))
   :num-tests 40})

;; THEOREM: ref-exists? is true for born and unborn refs alike, and
;; ref-commit-id answers nil exactly for unborn or absent refs.
(hst/deftrifecta-from-schema ref-exists-covers-unborn-refs
  refs/ref-exists?
  {:in  [:cat {:gen/gen (gen/fmap (fn [[ops n]] [(replayed-query ops) n])
                                  (gen/tuple gen-ops gen-name))}
         ifn? :string]
   :out (cio/out #'refs/ref-exists?)
   :rel (fn [[qf n] out]
          (let [m (model (:ops (meta qf)))]
            (and (= out (contains? m n))
                 (= (get m n) (refs/ref-commit-id qf n)))))
   :num-tests 40})

(deftest set-ref-and-delete-ref-return-nil
  (is (nil? (refs/set-ref! store/transact! "HEAD" "c1")))
  (is (= "c1" (refs/ref-commit-id store/query "HEAD")))
  (is (nil? (refs/delete-ref! store/transact! "HEAD")))
  (is (false? (refs/ref-exists? store/query "HEAD"))))

(deftest-golden ref-lifecycle
  "test/golden/action-algebra/refs-lifecycle.edn"
  (do (fresh-store!)
      (refs/set-ref! store/transact! refs/head-ref-name "c1")
      (refs/set-ref! store/transact! "topic" nil)
      (let [after-set (refs/list-refs store/query)]
        (refs/set-ref! store/transact! refs/head-ref-name "c2")
        (refs/delete-ref! store/transact! "topic")
        {:after-set    (into (sorted-map) after-set)
         :after-move   (into (sorted-map) (refs/list-refs store/query))
         :head         (refs/ref-commit-id store/query refs/head-ref-name)
         :topic-exists (refs/ref-exists? store/query "topic")})))
