;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.heal-scope-test
  "Trifecta + integration contract for the guarded heal-scope migration
.

   - trifecta on `plan-rewrites` (pure planning core): which stored scopes need
     rewriting given a canonicalization fn
   - integration on `heal-scope!`: dry-run is the default (no writes), apply
     normalizes to project-id, the op is idempotent, and a non-true :i-mean-it
     throws"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.heal-scope :as heal]
            [hive-carto.runtime.ports :as ports]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.mem-slot :as mem-slot]))

;; =============================================================================
;; Pure planning trifecta — plan-rewrites over a stubbed canon-fn
;; =============================================================================

(def ^:private canon-stubs
  {:identity    identity
   :path->pid   (fn [s] (if (str/includes? s "/") "PID" s))
   :nil-canon   (constantly nil)
   :blank-canon (constantly "")})

(def ^:private cases
  {:all-canonical {:rows [["e1" "P"] ["e2" "P"]]   :canon :identity}
   :path-rewrite  {:rows [["e1" "P"] ["e2" "a/b"]] :canon :path->pid}
   :nil-canon     {:rows [["e1" "a/b"]]            :canon :nil-canon}
   :blank-canon   {:rows [["e1" "a/b"]]            :canon :blank-canon}
   :empty         {:rows []                        :canon :identity}})

(defn run-plan-rewrites
  "Dispatch a case {:rows :canon} through the pure planner."
  [{:keys [rows canon]}]
  (heal/plan-rewrites rows (canon-stubs canon identity)))

(def ^:private gen-case
  (gen/fmap
   (fn [[rows canon]] {:rows rows :canon canon})
   (gen/tuple
    (gen/vector (gen/tuple gen/string-alphanumeric
                           (gen/elements ["P" "a/b" "hive-knowledge" "/x/y"]))
                0 5)
    (gen/elements (vec (keys canon-stubs))))))

(defn- rewrites-shape-ok?
  "Property predicate (receives OUTPUT): a vec of {:edge-id :from-scope :to-pid}
   where to-pid is a non-blank string differing from from-scope."
  [out]
  (and (vector? out)
       (every? (fn [{:keys [edge-id from-scope to-pid]}]
                 (and (string? edge-id)
                      (string? from-scope)
                      (string? to-pid) (seq to-pid)
                      (not= to-pid from-scope)))
               out)))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta heal-plan-rewrites-contract
  hive-carto.cartography.heal-scope-test/run-plan-rewrites
  {:golden-path   "test/golden/cartography/heal-scope/plan-rewrites.edn"
   :cases         cases
   :gen           gen-case
   :pred          rewrites-shape-ok?
   :property-type :pred
   :num-tests     100
   :mutations
   [["rewrite-canonical-too"
     (fn [{:keys [rows canon]}]
       (let [cf (canon-stubs canon identity)]
         (mapv (fn [[id s]] {:edge-id id :from-scope s :to-pid (cf s)}) rows)))]
    ["nil-to-pid"
     (fn [{:keys [rows canon]}]
       (let [cf (canon-stubs canon identity)]
         (->> rows
              (keep (fn [[id s]] (when (not= (cf s) s) {:edge-id id :from-scope s :to-pid nil})))
              vec)))]]})

;; =============================================================================
;; Integration — guarded apply against an isolated datascript slot
;; =============================================================================

(deftest heal-scope-dry-run-then-apply-idempotent
  ;; Runs against an in-memory store installed through runtime.ports. It used
  ;; to `requiring-resolve` hive-mcp's datascript store directly, so on a cold
  ;; classpath it did not fail — it ERRORED with FileNotFoundException before
  ;; asserting anything.
  (let [store       (mem-slot/create!)
        path-scope  "/home/charlie/PP/hive/hive-knowledge"
        scope-of-h2 (fn []
                      (slots/query :heal-test
                                   '[:find ?s .
                                     :where
                                     [?e :kg-edge/id "h2"]
                                     [?e :kg-edge/scope ?s]]))]
    (try
      (ports/with-ports
        (merge (mem-slot/port-map store)
               {:kg/infer-scope        (fn [p] (when (str/includes? p "hive-knowledge") "hive-knowledge"))
                :kg/resolve-project-id identity})
        (slots/transact! :heal-test
                         [{:kg-edge/id "h1" :kg-edge/from "A" :kg-edge/to "B"
                           :kg-edge/relation :depends-on :kg-edge/scope "hive-knowledge"}
                          {:kg-edge/id "h2" :kg-edge/from "C" :kg-edge/to "D"
                           :kg-edge/relation :depends-on :kg-edge/scope path-scope}])
        (testing "plan finds only the path-scoped edge"
          (let [plan (heal/plan-heal :heal-test)]
            (is (= 1 (:total plan)))
            (is (= "hive-knowledge" (:to-pid (first (:rewrites plan)))))))
        (testing "dry-run is the default — writes nothing"
          (let [dr (heal/heal-scope! :heal-test)]
            (is (true? (get-in dr [:ok :dry-run?])))
            (is (= 0 (get-in dr [:ok :applied])))
            (is (= path-scope (scope-of-h2)) "stored scope unchanged after dry-run")))
        (testing ":i-mean-it true applies the normalization"
          (let [ap (heal/heal-scope! :heal-test :i-mean-it true)]
            (is (false? (get-in ap [:ok :dry-run?])))
            (is (= 1 (get-in ap [:ok :applied])))
            (is (= "hive-knowledge" (scope-of-h2)) "stored scope normalized to project-id")))
        (testing "idempotent — nothing left to heal"
          (is (= 0 (:total (heal/plan-heal :heal-test))))))
      (finally (mem-slot/destroy! store)))))

(deftest heal-scope-guard-throws-on-non-true
  (testing "a truthy-but-not-true :i-mean-it throws (loud), never silently applies"
    (is (thrown? clojure.lang.ExceptionInfo
                 (heal/heal-scope! :no-such-slot :i-mean-it "yes")))))
