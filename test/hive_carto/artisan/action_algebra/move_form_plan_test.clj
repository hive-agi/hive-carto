;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.move-form-plan-test
  "Live resolver contract for a move-form plan.

   The fixture is a real on-disk source pair, while Carto graph reads are a
   tiny deterministic seam. It proves the effectful resolver yields complete
   facts and the pure core lowers only an executable, exact-libspec move."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-test.sandbox :as sb]
            [hive-carto.artisan.action-algebra.core :as core]
            [hive-carto.artisan.action-algebra.resolve-ctx :as resolve-ctx]
            [hive-carto.artisan.action-algebra.tier :as tier]
            [hive-carto.artisan.carto.read :as cq]
            [hive-carto.carto-editing.patch :as patch]))

(def ^:private qn "acme.source/normalize")

(def ^:private source-text
  "(ns acme.source\n  (:require [clojure.string :as str]))\n\n(defn normalize [s]\n  (str/trim s))\n")

(def ^:private target-text
  "(ns acme.dest)\n\n(defn marker [] :ok)\n")

(def ^:private incompatible-target-text
  "(ns acme.incompatible\n  (:require [clojure.string :as strings]))\n")

(defn- move-action [target]
  {:adt/type :Action
   :adt/variant :action/move-form
   :qn qn
   :to-file target})

(defn- resolve-live [source target scope]
  (with-redefs [cq/carto-definition (fn [{requested :qn}]
                                      (when (= qn requested) [{:file source}]))
                cq/carto-callers    (constantly [])
                cq/carto-callees    (fn [{requested :qn}]
                                      (if (= qn requested)
                                        [{:qn "clojure.string/trim"}]
                                        []))
                tier/ns-tiers       (constantly {})]
    (resolve-ctx/resolve-ctx {:qn qn
                              :verb :action/move-form
                              :to-file target
                              :scope scope})))

(defn- op-of [patch variant]
  (some #(when (= variant (:adt/variant %)) %) (patch/flatten-patch patch)))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftest resolved-existing-target-is-executable-and-reviewable
  (sb/with-sandbox [s {"src/acme/source.clj" source-text
                       "src/acme/dest.clj" target-text}
                    {:prefix "aa-move-plan"}]
    (let [source ((:file s) "src/acme/source.clj")
          target ((:file s) "src/acme/dest.clj")
          ctx    (resolve-live source target (:dir s))
          verdict (:ok (core/plan (move-action target) ctx))
          req    (:move/requirements ctx)
          add    (op-of (:patch verdict) :patch/add-require)]
      (testing "resolver's intent + territory facts are complete"
        (is (= :existing (get-in ctx [:move/target :status])))
        (is (= "acme.dest" (get-in ctx [:move/target :ns])))
        (is (= (get-in ctx [:source qn]) (get-in ctx [:proposed qn])))
        (is (= #{"clojure.string"} (get-in ctx [:requires qn])))
        (is (= #{} (get-in ctx [:effect-set qn])))
        (is (= :resolved (:status req)))
        (is (= [{:ns "clojure.string" :as "str"}] (:source-specs req)))
        (is (= [{:ns "clojure.string" :as "str"}] (:add-specs req))))
      (testing "pure lowering preserves the exact libspec and exposes full move data"
        (is (= :compiled (:patch-status verdict)))
        (is (= {:ns "clojure.string" :as "str"}
               (select-keys add [:ns :as])))
        (is (= (get-in ctx [:move/target]) (get-in verdict [:move :target])))
        (is (= req (get-in verdict [:move :requirements])))
        (is (true? (get-in verdict [:move :effects :resolved?])))
        (is (:reversible? verdict))))))

(deftest missing-or-incompatible-target-never-lowers-a-patch
  (sb/with-sandbox [s {"src/acme/source.clj" source-text
                       "src/acme/incompatible.clj" incompatible-target-text}
                    {:prefix "aa-move-refusal"}]
    (let [source       ((:file s) "src/acme/source.clj")
          missing      ((:file s) "src/acme/missing.clj")
          incompatible ((:file s) "src/acme/incompatible.clj")
          missing-v    (:ok (core/plan (move-action missing)
                                       (resolve-live source missing (:dir s))))
          conflict-v   (:ok (core/plan (move-action incompatible)
                                       (resolve-live source incompatible (:dir s))))]
      (testing "missing files are not created by a generic move patch"
        (is (= :missing (get-in missing-v [:move :target :status])))
        (is (nil? (:patch missing-v)))
        (is (= :needs-target (get-in missing-v [:patch-status :error])))
        (is (= :existing-target-file (get-in missing-v [:patch-status :need])))
        (is (false? (:reversible? missing-v))))
      (testing "an incompatible existing alias is a refusal, not a widened require"
        (is (seq (get-in conflict-v [:move :requirements :conflicts])))
        (is (nil? (:patch conflict-v)))
        (is (= :require-conflict (get-in conflict-v [:patch-status :error])))
        (is (false? (:reversible? conflict-v)))))))
