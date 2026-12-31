;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.multi-default-test
  "The detector -> generated-code vertical for the :multi-default formula:
   a dyn-dispatch row (a defmulti with no :default method) projects to a
   :multi-totality smell, the rule-chain auto-selects the formula, and the
   planner lowers it to an :add-require + :insert-form into the multi's own
   EXISTING file. Covers the arity/variadic split, refusal teeth, and the
   closed smell variant."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.kernel.patch :as kp]
            [hive-carto.cartography.detectors.dyn-dispatch :as dd]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.formulas.binds :as binds]))

(defn- entry
  "The shipped :multi-default formula, parsed + validated."
  []
  (let [res (registry/parse-entry
             (slurp (io/resource "carto/formulas/multi_default.edn")))]
    (is (r/ok? res) (str "multi_default.edn must parse: " (pr-str (:error res))))
    (:ok res)))

(defn- row
  "A dyn-dispatch detector row for a 2-arity multi with no :default."
  ([] (row ["event" "ctx"]))
  ([arglist]
   (first (dd/multis->candidates
           {"acme.events/handle"
            {:file    "/home/dev/proj/src/acme/events.clj"
             :line    12
             :methods [{:dispatch-val ":created" :arglist arglist}
                       {:dispatch-val ":deleted" :arglist arglist}]}}))))

(defn- planned
  "smell -> [selection delta] through the live rule-chain + planner."
  [smell]
  (let [sel (rules/select smell)
        res (plan/plan (entry) {:bindings (:bindings sel)
                                :mode     (:mode sel)
                                :facts    (:facts sel)})]
    (is (r/ok? res) (pr-str (:error res)))
    [sel (:ok res)]))

;; =============================================================================
;; m1 — the detector row projects to a closed :multi-totality smell
;; =============================================================================

(deftest row-projects-to-closed-smell-variant
  (let [smell (dd/row->smell (row))]
    (is (m/validate (reg/schema :hive.formula/smell.multi-totality) smell))
    (is (m/validate (reg/schema :hive.formula/smell) smell)
        "every variant also satisfies the base smell contract")
    (is (= :multi-totality (:kind smell)))
    (is (= "handle" (:multi-name smell)))
    (is (= 2 (:arity smell)))
    (is (false? (:variadic? smell)))
    (is (= [":created" ":deleted"] (:dispatch-vals smell)))))

(deftest row-without-observed-arity-projects-to-nothing
  (is (nil? (dd/row->smell (row nil)))
      "no sibling arg vector -> no smell: the default's shape is unknown"))

(deftest arglist-arity-split
  (is (= {:arity 2 :variadic? false} (dd/arglist->arity ["event" "ctx"])))
  (is (= {:arity 0 :variadic? false} (dd/arglist->arity [])))
  (is (= {:arity 1 :variadic? true} (dd/arglist->arity ["a" "&" "more"]))))

(deftest arglist-read-positionally-not-by-tag
  (testing "a vector dispatch value is not mistaken for the arg vector"
    (is (= ["a" "b"]
           (dd/defmethod-arglist "(defmethod m [:x :y] [a b] (+ a b))"))))
  (testing "keyword dispatch"
    (is (= ["a"] (dd/defmethod-arglist "(defmethod m :k [a] a)"))))
  (is (nil? (dd/defmethod-arglist "not clojure ("))))

;; =============================================================================
;; m2 — the rule-chain auto-selects, the planner generates into the existing ns
;; =============================================================================

(deftest totality-gap-generates-default-into-existing-ns
  (let [smell (dd/row->smell (row))
        [sel delta] (planned smell)]
    (testing "the chain auto-selects on a mechanical, purely additive fix"
      (is (= :auto-select (:status sel)))
      (is (= :multi-default (:formula sel)))
      (is (= :multi-totality->multi-default (:rule/id sel)))
      (is (= :brownfield (:mode sel))))
    (testing "the absolute detector path binds to a project-relative render"
      (is (= "src" (get-in sel [:bindings :src-dir])))
      (is (= "acme/events" (get-in sel [:bindings :base-path]))))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (let [ins (first (filter #(= :insert-form (:op %)) (:ops delta)))]
      (testing "one form, inserted into the multi's own file"
        (is (some? ins))
        (is (= "src/acme/events.clj" (:file ins)))
        (is (= "acme.events" (:ns ins)))
        (is (empty? (filter #(= :create-ns (:op %)) (:ops delta)))))
      (testing "the generated default matches the multi's arity"
        (is (str/includes? (:source ins) "(defmethod handle :default"))
        (is (str/includes? (:source ins) "[_arg0 _arg1]"))
        (is (str/includes? (:source ins) ":acme.events/unhandled")))
      (testing "hive-dsl.result is required into the existing file"
        (is (= [{:op :add-require :file "src/acme/events.clj"
                 :ns "hive-dsl.result" :as "r"}]
               (filterv #(= :add-require (:op %)) (:ops delta))))))
    (testing "the delta lowers to an insert patch and is NOT greenfield-additive"
      (let [patch (:ok (emit/delta->patch delta))]
        (is (some #(= :patch/insert-form (:adt/variant %))
                  (kp/flatten-patch patch)))
        (is (false? (emit/greenfield-additive? patch))
            "inserting into a pre-existing file can redefine a var")))))

(deftest variadic-multi-gets-a-variadic-default
  (let [smell (dd/row->smell (row ["event" "&" "opts"]))
        [_ delta] (planned smell)
        ins (first (filter #(= :insert-form (:op %)) (:ops delta)))]
    (is (true? (:variadic? smell)))
    (is (str/includes? (:source ins) "[& _args]"))
    (is (str/includes? (:source ins) "(vec _args)"))))

;; =============================================================================
;; m3 — refusal teeth
;; =============================================================================

(deftest teeth
  (testing "a smell whose file breaks the ns->path convention cannot bind"
    (let [smell (assoc (dd/row->smell (row)) :file "/elsewhere/handle.clj")
          sel (rules/select smell)]
      (is (= :needs-review (:status sel)))
      (is (= :formula/insufficient-smell (:reason sel)))))
  (testing "greenfield is not a mode this formula offers"
    (let [sel (rules/select (dd/row->smell (row)))
          res (plan/plan (entry) {:bindings (:bindings sel)
                                  :mode     :greenfield
                                  :facts    (:facts sel)})]
      (is (r/err? res))
      (is (= :formula/unsupported-mode (:error res)))))
  (testing "a multi whose ns is not a fact cannot be generated into"
    (let [sel (rules/select (dd/row->smell (row)))
          res (plan/plan (entry) {:bindings (:bindings sel)
                                  :mode     :brownfield
                                  :facts    {:nses #{} :forms {}}})]
      (is (r/ok? res))
      (is (= [:create-ns] (mapv :op (:ops (:ok res))))
          "an absent ns is created, never insert-form'd into"))))

;; =============================================================================
;; m4 — schema-synthesized coverage (hive-schemas.test)
;; =============================================================================

(hst/deftrifecta-from-schema arglist-arity-tests
  hive-carto.cartography.detectors.dyn-dispatch/arglist->arity
  {:in       [:vector :string]
   :out      [:map {:closed true}
              [:arity [:int {:min 0}]]
              [:variadic? :boolean]]
   :contract true
   :num-tests 200
   :mutation false})

(hst/deftrifecta-from-schema totality-smell-binds
  hive-carto.cartography.formulas.binds/totality-gap->bindings
  {:in       :hive.formula/smell.multi-totality
   :out      [:or [:map [:ok :any]] [:map [:error :qualified-keyword]]]
   :contract true
   :num-tests 100
   :mutation false})
