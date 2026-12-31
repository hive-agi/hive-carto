;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.emit.qa-lsp-trifecta-test
  "Trifecta (golden + property + mutation) for the :test/lsp facet verdict, plus
   unit pins for the lawful/throwing adapter partition and the planned rows the
   manifest cites. The verdict is pure: reference + per-adapter observations in,
   {:status :divergent :observed} out, so one divergent adapter must refute the
   facet no matter how many others agree."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.formulas.emit.qa :as qa]
            [hive-carto.cartography.formulas.emit.safety :as safety]))

;; ---------------------------------------------------------------------------
;; Builders
;; ---------------------------------------------------------------------------

(defn- verdict-shape
  "Stable EDN projection: the status and the divergent adapter keys."
  [verdict]
  (select-keys verdict [:status :divergent]))

(def ^:private adapter-keys
  [:alpha :beta :gamma :delta])

(def ^:private gen-diverging-args
  "Arg vectors [reference observations] where exactly one adapter returns a
   result different from the reference, among any number of agreeing adapters.
   The keys come from one shuffle of the pool, so the divergent adapter is
   distinct from the agreeing ones by construction rather than by filtering."
  (gen/let [[bad & others] (gen/shuffle adapter-keys)
            n-good (gen/choose 0 2)
            value gen/small-integer]
    [{:result value}
     (into [{:adapter bad :result (inc value)}]
           (map (fn [k] {:adapter k :result value}))
           (take n-good others))]))

(defn- refuted-with-divergent?
  "The facet is refuted and names exactly the adapter that differed."
  [verdict]
  (and (= :refuted (:status verdict))
       (= 1 (count (:divergent verdict)))))

(defn- aggregate-green
  "A deliberately lenient judge, built without calling the subject: it passes
   whenever most adapters agree, hiding a lone divergent one."
  [reference observations]
  (let [agree (count (filter #(= (:result reference) (:result %)) observations))]
    {:status (if (> (* 2 agree) (count observations)) :confirmed :refuted)
     :divergent []}))

;; ---------------------------------------------------------------------------
;; Trifecta
;; ---------------------------------------------------------------------------

(deftrifecta lsp-facet-status
  hive-carto.cartography.formulas.emit.qa/lsp-facet-status
  {:apply?        true
   :golden-path   "test/golden/formulas/lsp-facet-status.edn"
   :cases
   {:no-observations     [{:result 1} []]
    :all-agree           [{:result 1} [{:adapter :a :result 1} {:adapter :b :result 1}]]
    :one-divergent       [{:result 1} [{:adapter :a :result 1} {:adapter :b :result 2}]]
    :divergent-hidden-by-majority
    [{:result 1} [{:adapter :a :result 1} {:adapter :b :result 1}
                  {:adapter :c :result 1} {:adapter :d :result 9}]]
    :adapter-throws      [{:result 1} [{:adapter :a :result 1}
                                       {:adapter :b :threw "boom"}]]
    :nil-result-agrees   [{:result nil} [{:adapter :a :result nil}]]}
   :xf            verdict-shape
   :gen           gen-diverging-args
   :pred          refuted-with-divergent?
   :property-type :pred-fn
   :num-tests     100
   :mutations
   [["aggregate-green" aggregate-green]
    ["always-confirmed" (fn [_ _] {:status :confirmed :divergent []})]]})

;; ---------------------------------------------------------------------------
;; Unit pins
;; ---------------------------------------------------------------------------

(def ^:private mixed-bindings
  {:methods [{:name 'tick :args []} {:name 'fetch :args ['k]}]
   :adapters [{:key :zeta :kind :non-throwing}
              {:key :system}
              {:key :alpha :kind :non-throwing}
              {:key :stub :kind :throwing}]})

(deftest only-declared-non-throwing-adapters-are-lawful
  (is (= [:alpha :zeta] (mapv :key (qa/lawful-adapters mixed-bindings))))
  (is (= [:stub :system] (mapv :key (qa/throwing-adapters mixed-bindings)))
      "missing or unknown kind is never presumed lawful")
  (is (= [] (qa/lawful-adapters {:adapters [{:key :system}]})))
  (is (= [] (qa/lawful-adapters {}))))

(deftest adapter-kind-is-a-closed-declaration
  (testing "declared kinds and an absent kind pass the safety gate"
    (is (nil? (safety/adapter-safety-error (:adapters mixed-bindings)))))
  (testing "an unknown or mistyped kind is refused, never silently a stub"
    (doseq [kind [:lawful "non-throwing" nil 'non-throwing]]
      (let [err (safety/adapter-safety-error [{:key :ok :kind :throwing}
                                              {:key :bad :kind kind}])]
        (is (= {:field :adapters :index 1 :member :kind
                :reason :unknown-adapter-kind}
               (select-keys err [:field :index :member :reason]))
            (pr-str kind))))))

(deftest lsp-plan-is-method-times-lawful-adapter-and-never-observed
  (let [rows (qa/lsp-plan-rows mixed-bindings)]
    (is (= 4 (count rows)))
    (is (= [[:tick :alpha] [:tick :zeta] [:fetch :alpha] [:fetch :zeta]]
           (mapv (juxt (comp keyword name :method) :adapter) rows)))
    (is (every? #(= :planned (:status %)) rows))
    (is (every? #(= :test/lsp (:facet %)) rows))
    (is (empty? (qa/lsp-plan-rows {:methods [{:name 'tick :args []}]
                                   :adapters [{:key :system}]}))
        "throwing stubs get no relation rows")))

(deftest one-divergent-adapter-refutes-despite-majority-agreement
  (let [verdict (qa/lsp-facet-status
                 {:result 1}
                 [{:adapter :a :result 1} {:adapter :b :result 1}
                  {:adapter :c :result 1} {:adapter :d :result 2}])]
    (is (= :refuted (:status verdict)))
    (is (= [:d] (:divergent verdict)))
    (is (= [true true true false] (mapv :agrees? (:observed verdict)))
        "every adapter keeps its own evidence row")))

(deftest a-throwing-adapter-refutes-and-no-evidence-is-unobserved
  (testing "an adapter that throws is divergent, not skipped"
    (let [verdict (qa/lsp-facet-status {:result 1}
                                       [{:adapter :a :result 1}
                                        {:adapter :b :threw "boom"}])]
      (is (= :refuted (:status verdict)))
      (is (= [:b] (:divergent verdict)))))
  (testing "a row carrying both a matching result and a throw is divergent"
    (let [verdict (qa/lsp-facet-status {:result 1}
                                       [{:adapter :a :result 1 :threw "late"}])]
      (is (= :refuted (:status verdict)))
      (is (= [:a] (:divergent verdict)))))
  (testing "no observations never reads as confirmed"
    (is (= :unobserved (:status (qa/lsp-facet-status {:result 1} []))))))
