;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.formula-authoring-trifecta-test
  "Formula authoring over MCP: list / get / add-from-EDN. `add` rides
   registry/parse-entry, so its refusals are the loader's; an accepted entry
   is registered :unproven and written to the pending dir, never resources/.
   Every effect is a stub port injected through run-authoring's deps."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.handlers.formulas :as formulas]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private base-entry
  {:formula/id :authored-dead-form
   :formula/version 1
   :name "authored-dead-form"
   :description "Agent-authored twin of remove-dead-form."
   :mechanism :defn
   :lens #{:cppb/boundary}
   :modes #{:brownfield}
   :params-schema :hive.formula/remove-dead-form-params
   :blueprint {:nses []}
   :edges-fn :hive.formula.edges/remove-dead-form
   :rewrite-fn :hive.formula.rewrite/remove-dead-form
   :obligations #{}
   :certify {:required-tier :structural
             :post-tier :structural
             :on-shortfall :needs-review}})

(def ^:private scenarios
  {:valid base-entry
   :unknown-gen
   (assoc base-entry :blueprint
          {:nses [{:role :adapter :slot :x :ns "?base-ns"
                   :file "?src-dir/?base-path.clj" :on-exists :insert
                   :forms [{:gen :no.such/gen}]}]})
   :unknown-params-schema
   (assoc base-entry :params-schema :no.such/params)})

(defn- stub-deps
  "Registry, scope and pending-file ports as in-memory stubs. Returns
   {:deps :registered :written}."
  []
  (let [registered (atom {})
        written (atom {})]
    {:registered registered
     :written written
     :deps {:load-formulas! (fn [] {:registered 0})
            :list-formulas (fn [] (vec (sort (keys @registered))))
            :get-formula (fn [id] (get-in @registered [id :entry]))
            :authored-formulas
            (fn [] (into {} (map (fn [[k v]] [k (dissoc v :entry)])) @registered))
            :register-authored!
            (fn [entry path]
              (swap! registered assoc (:formula/id entry)
                     {:entry entry :proof-status :unproven :pending-file path})
              entry)
            :resolve-scope-fn (fn [_] {:ok {:scope "demo" :project-dir "/demo"}})
            :write-pending-fn
            (fn [dir id source]
              (let [path (str dir "/.carto/formulas-pending/"
                              (formulas/pending-file-name id))]
                (swap! written assoc path source)
                path))}}))

(defn exercise-add
  "Run `add` for one scenario against stub ports and summarise what the
   handler answered and what it did to the registry and the pending dir."
  [scenario]
  (let [{:keys [deps registered written]} (stub-deps)
        out (formulas/run-authoring
             {:action "add" :scope "demo" :edn (pr-str (scenarios scenario))}
             deps)]
    {:status (:status out)
     :error (:error out)
     :proof-status (:proof-status out)
     :registered (vec (sort (keys @registered)))
     :pending (vec (sort (keys @written)))
     :under-resources? (boolean (some #(str/includes? % "resources/")
                                      (keys @written)))}))

(deftrifecta formula-authoring-add
  exercise-add
  {:golden-path "test/golden/hive-carto/formula-authoring-add.edn"
   :cases {:valid :valid
           :unknown-gen :unknown-gen
           :unknown-params-schema :unknown-params-schema}
   :gen (gen/elements (keys scenarios))
   :pred (fn [{:keys [status error registered pending under-resources?]}]
           (and (not under-resources?)
                (if (= :registered status)
                  (and (nil? error) (= 1 (count registered)) (= 1 (count pending)))
                  (and (keyword? error) (empty? registered) (empty? pending)))))
   :num-tests 20
   :mutations [["registers-without-validation"
                (fn [_] {:status :registered :error nil :proof-status :unproven
                         :registered [:authored-dead-form]
                         :pending ["/demo/.carto/formulas-pending/authored-dead-form.edn"]
                         :under-resources? false})]
               ["writes-straight-to-resources"
                (fn [_] {:status :registered :error nil :proof-status :unproven
                         :registered [:authored-dead-form]
                         :pending ["/demo/resources/carto/formulas/authored-dead-form.edn"]
                         :under-resources? true})]]})

(deftest list-and-get-see-the-authored-entry
  (let [{:keys [deps]} (stub-deps)
        _ (formulas/run-authoring
           {:action "add" :scope "demo" :edn (pr-str base-entry)} deps)
        listed (formulas/run-authoring {:action "list"} deps)
        got (formulas/run-authoring {:action "get" :formula "authored-dead-form"} deps)
        missing (formulas/run-authoring {:action "get" :formula "nope"} deps)]
    (testing "list names the authored id as unproven"
      (is (= [{:formula/id :authored-dead-form :proof-status :unproven}]
             (:formulas listed))))
    (testing "get returns the parsed entry"
      (is (= base-entry (:entry got)))
      (is (= :unproven (:proof-status got))))
    (testing "an unknown id is data, not a throw"
      (is (= :formula/not-found (:error missing))))))

(deftest add-refuses-a-shipped-id-and-missing-edn
  (let [{:keys [deps]} (stub-deps)
        shipped (assoc deps :get-formula (fn [_] base-entry))]
    (is (= :formula/id-conflict
           (:error (formulas/run-authoring
                    {:action "add" :scope "demo" :edn (pr-str base-entry)}
                    shipped))))
    (is (= :formula/edn-required
           (:error (formulas/run-authoring {:action "add" :scope "demo"} deps))))))

(deftest handle-formula-routes-authoring-actions
  (let [{:keys [deps]} (stub-deps)
        {:keys [text]} (formulas/handle-formula {:action "list"} deps)]
    (is (string? text))
    (is (str/includes? text "formulas")
        "an authoring action answers the list envelope, not a plan")
    (is (not (str/includes? text "selection")))))
