;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.registry-test
  "Formula loader tests: shipped-EDN coherence with the W1 exemplar and its
   goldens, multi-dispatch goldens + kondo + hygiene, parse/validate teeth,
   registry ops with snapshot-restore isolation, and schema-driven coverage
   of blueprint-gens."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.formulas.emit-test :as emit-test]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.verify.rungs :as rungs]
            [hive-schemas.test :as hst]
            [hive-test.golden :as golden]))

(use-fixtures :once
  (fn [f]
    (let [before @registry/formulas]
      (try (f) (finally (reset! registry/formulas before))))))

(defn- load-shipped
  "Parse a shipped formula resource -> validated entry (assert ok)."
  [fname]
  (let [res (registry/parse-entry (slurp (io/resource (str "carto/formulas/" fname))))]
    (is (r/ok? res) (str fname " must parse: " (pr-str (:error res))))
    (:ok res)))

(defn- render-rows
  "slot -> render-ns ok value for blueprint `rows` over `bindings`.
   ns-level :for-each rows expand once per collection item."
  [rows bindings]
  (let [ctx {:bindings bindings :mode :greenfield}]
    (into {}
          (mapcat (fn [row]
                    (if-let [coll-key (:for-each row)]
                      (map (fn [item]
                             [(keyword (str (name (:slot row)) "-" (name (:key item))))
                              (:ok (emit/render-ns row (assoc ctx :adapter item)))])
                           (get bindings coll-key))
                      [[(:slot row) (:ok (emit/render-ns row ctx))]])))
          rows)))

(deftest dip-port-edn-coherence
  (let [entry (load-shipped "dip_port.edn")]
    (is (= :dip-port (:formula/id entry)))
    (is (= :defprotocol (:mechanism entry)))
    (is (= emit-test/dip-port-nses (get-in entry [:blueprint :nses]))
        "EDN blueprint must equal the emit-test exemplar rows")))

(deftest dip-port-edn-drives-w1-goldens
  (let [entry (load-shipped "dip_port.edn")
        rendered (render-rows (get-in entry [:blueprint :nses]) emit-test/clock-bindings)]
    (doseq [[slot fname] [[:schema "schema.edn"]
                          [:port "port.edn"]
                          [:in-memory "in_memory.edn"]
                          [:adapter-system "system.edn"]
                          [:core "core.edn"]
                          [:boundary "boundary.edn"]
                          [:core-test "core_test.edn"]]]
      (let [rendered-ns (get rendered slot)]
        (is (some? rendered-ns) (str slot " must render ok"))
        (golden/assert-golden (str "test/golden/formulas/dip_port/" fname)
                              (:source rendered-ns))))))

(def store-bindings
  "dip-port exemplar with arity-0, arity-1 and arity-2 methods on one port."
  {:base-ns "acme.store"
   :base-path "acme/store"
   :port-name 'Store
   :methods [{:name 'tick :args [] :in-schema [:map]
              :out-schema :acme.store/version :doc "Bump the version."}
             {:name 'fetch :args '[k] :in-schema :acme.store/k
              :out-schema :acme.store/record}
             {:name 'put :args '[k v] :in-schema :acme.store/k
              :out-schema :acme.store/version}]
   :adapters [{:key :memory}]
   :value-objects {:acme.store/k [:string {:min 1}]
                   :acme.store/version [:int {:min 0}]
                   :acme.store/record [:map [:id :acme.store/k] [:v :int]]}})

(deftest dip-port-args-goldens
  (let [entry (load-shipped "dip_port.edn")
        rendered (render-rows (get-in entry [:blueprint :nses]) store-bindings)]
    (doseq [[slot fname] [[:schema "schema.edn"]
                          [:port "port.edn"]
                          [:in-memory "in_memory.edn"]
                          [:adapter-memory "memory.edn"]
                          [:core "core.edn"]
                          [:boundary "boundary.edn"]
                          [:core-test "core_test.edn"]]]
      (let [rendered-ns (get rendered slot)]
        (is (some? rendered-ns) (str slot " must render ok"))
        (golden/assert-golden (str "test/golden/formulas/dip_port_args/" fname)
                              (:source rendered-ns))))))

(def event-bindings
  "Fixed multi-dispatch exemplar bindings (two variants)."
  {:base-ns "acme.events"
   :base-path "acme/events"
   :multi-name 'handle-event
   :dispatch-key :event/kind
   :in-schema [:map [:event/kind :keyword] [:event/payload [:map [:v :int]]]]
   :out-schema [:map [:ok :boolean]]
   :variants [{:key :created} {:key :deleted}]
   :value-objects {:acme.events/kind :keyword}})

(deftest multi-dispatch-goldens
  (let [entry (load-shipped "multi_dispatch.edn")
        rendered (render-rows (get-in entry [:blueprint :nses]) event-bindings)]
    (doseq [[slot fname] [[:schema "schema.edn"]
                          [:multi "multi.edn"]
                          [:methods "methods.edn"]
                          [:multi-test "multi_test.edn"]]]
      (let [rendered-ns (get rendered slot)]
        (is (some? rendered-ns) (str slot " must render ok"))
        (golden/assert-golden (str "test/golden/formulas/multi_dispatch/" fname)
                              (:source rendered-ns))))))

(deftest multi-dispatch-kondo-teeth
  (let [entry (load-shipped "multi_dispatch.edn")
        rendered (render-rows (get-in entry [:blueprint :nses]) event-bindings)
        tmp (str (java.nio.file.Files/createTempDirectory
                  "formulas-registry"
                  (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [[slot rendered-ns] rendered]
      (let [f (io/file tmp (:file rendered-ns))]
        (io/make-parents f)
        (spit f (:source rendered-ns))
        (let [report (rungs/run-ladder {:file (str f)} {:rungs #{:structural}})]
          (is (:all-ok report)
              (str slot " structural rung: " (pr-str (:reports report)))))))))

(deftest multi-dispatch-hygiene
  (let [entry (load-shipped "multi_dispatch.edn")
        rendered (render-rows (get-in entry [:blueprint :nses]) event-bindings)]
    (doseq [[slot rendered-ns] rendered]
      (is (empty? (emit/hygiene-lint (:source rendered-ns))) (str slot)))))

(deftest parse-entry-teeth
  (testing "malformed EDN -> :formula/parse"
    (let [res (registry/parse-entry "{:formula/id")]
      (is (r/err? res))
      (is (= :formula/parse (:error res)))))
  (testing "shape violation -> :formula/invalid-entry"
    (let [res (registry/parse-entry "{:formula/id :nope}")]
      (is (r/err? res))
      (is (= :formula/invalid-entry (:error res)))))
  (testing "unknown :gen -> :formula/unknown-gen"
    (let [entry (load-shipped "dip_port.edn")
          doctored (assoc-in entry [:blueprint :nses 0 :forms 0 :gen] :nope/gen)
          res (registry/parse-entry (pr-str doctored))]
      (is (r/err? res))
      (is (= :formula/unknown-gen (:error res)))
      (is (= [:nope/gen] (:gens res)))))
  (testing "unresolvable :params-schema -> :formula/unknown-params-schema"
    (let [entry (load-shipped "dip_port.edn")
          doctored (assoc entry :params-schema :nope/params)
          res (registry/parse-entry (pr-str doctored))]
      (is (r/err? res))
      (is (= :formula/unknown-params-schema (:error res)))))
  (testing "unknown :edges-fn -> :formula/unknown-edges-fn"
    (let [entry (load-shipped "dip_port.edn")
          doctored (assoc entry :edges-fn :nope/edges)
          res (registry/parse-entry (pr-str doctored))]
      (is (r/err? res))
      (is (= :formula/unknown-edges-fn (:error res)))
      (is (= :nope/edges (:edges-fn res)))))
  (testing "an obligation no law family registers -> :formula/unknown-obligation"
    (let [entry (load-shipped "dip_port.edn")
          doctored (assoc entry :obligations #{:hive.formula.law/no-such-law})
          res (registry/parse-entry (pr-str doctored))]
      (is (r/err? res))
      (is (= :formula/unknown-obligation (:error res)))
      (is (= #{:hive.formula.law/no-such-law} (:obligations res)))))
  (testing "the obligations the shipped entry actually declares still parse"
    (let [entry (load-shipped "dip_port.edn")]
      (is (r/ok? (registry/parse-entry (pr-str entry)))))))

(deftest load-shipped-formulas
  (let [summary (registry/load-edn-formulas!)]
    (is (= [] (:skipped summary)) (pr-str (:skipped summary)))
    (is (<= 2 (:registered summary)))
    (is (= :dip-port (:formula/id (registry/get-formula :dip-port))))
    (is (some #{:multi-dispatch} (registry/list-formulas)))))

(hst/deftrifecta-from-schema blueprint-gens-tests
  hive-carto.cartography.formulas.registry/blueprint-gens
  {:in :hive.formula/entry
   :out [:vector :qualified-keyword]
   :contract true
   :num-tests 25
   :mutation false})
