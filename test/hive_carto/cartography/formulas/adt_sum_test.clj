;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.adt-sum-test
  "The case-ladder -> `:adt-sum` vertical: a keyword `case` ladder with NO
   default projects to a closed :adt-sum smell, the rule chain selects the
   formula, and the planner lowers it to a fresh `defadt` namespace plus an
   in-place rewrite of the ladder into `adt-case`.

   Contracts pinned here:
   - a ladder WITH a default is open dispatch: it projects to no :adt-sum smell
   - the rewrite changes the head, the type and the dispatch expression and
     leaves every branch body byte-identical
   - a ladder whose branches disagree with the declared variants is refused
   - the generated `adt` ns and its contract test render, parse and lint clean
   - the rewritten source, loaded beside the generated sum, expands under the
     real `adt-case` macro (its exhaustiveness check is the oracle)"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.case-ladder :as cl]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.binds :as binds]
            [hive-carto.cartography.formulas.emit :as emit]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.formulas.rewrites :as rewrites]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-schemas.test :as hst]
            [hive-spi.schema.registry :as reg]
            [hive-test.golden :as golden]
            [malli.core :as m]))

(def ^:private closed-source
  (str "(defn describe\n"
       "  [evt]\n"
       "  (case (:type evt)\n"
       "    :created (str \"made \" (:id evt))\n"
       "    :deleted (str \"gone \" (:id evt))))"))

(def ^:private open-source
  (str "(defn describe\n"
       "  [evt]\n"
       "  (case (:type evt)\n"
       "    :created \"made\"\n"
       "    :deleted \"gone\"\n"
       "    \"unknown\"))"))

(defn- entry []
  (let [res (registry/parse-entry (slurp (io/resource "carto/formulas/adt_sum.edn")))]
    (is (r/ok? res) (pr-str (:error res)))
    (:ok res)))

(defn- row [source]
  (cl/source->row {:qn "acme.events/describe" :file "src/acme/events.clj"
                   :line 3 :source source}))

(defn- planned [source]
  (let [smell (cl/row->adt-smell (row source))
        sel   (rules/select smell)]
    [sel (plan/plan (entry) (select-keys sel [:bindings :mode :facts]))]))

(deftest closed-ladder-projects-to-the-adt-smell
  (let [smell (cl/row->adt-smell (row closed-source))]
    (is (m/validate (reg/schema :hive.formula/smell.adt-sum) smell))
    (is (m/validate (reg/schema :hive.formula/smell) smell))
    (is (= :adt-sum (:kind smell)))
    (is (= [:created :deleted] (:variant-keys smell)))))

(deftest a-ladder-with-a-default-is-open-dispatch-not-a-sum
  (is (nil? (cl/row->adt-smell (row open-source)))))

(deftest rule-selects-adt-sum-and-stays-under-review
  (let [[sel _] (planned closed-source)]
    (is (= :adt-sum (:formula sel)))
    (is (= :adt-sum->adt-sum (:rule/id sel)))
    (is (= :needs-review (:status sel)) "0.7 < default threshold")
    (is (= :brownfield (:mode sel)))
    (is (= 'DescribeKind (get-in sel [:bindings :adt-name])))
    (is (= :type (get-in sel [:bindings :discriminator])))
    (is (= [{:key :created} {:key :deleted}] (get-in sel [:bindings :variants])))))

(deftest plan-creates-the-sum-and-rewrites-the-ladder
  (let [[_ res] (planned closed-source)
        delta   (:ok res)
        ops     (:ops delta)]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= #{"acme.events.describe.adt" "acme.events.describe.adt-test"}
           (into #{} (comp (filter #(= :create-ns (:op %))) (map :ns)) ops)))
    (let [rw (first (filter #(= :rewrite-form (:op %)) ops))]
      (is (str/includes? (:source rw) "(dsl-adt/adt-case adt/DescribeKind"))
      (is (str/includes? (:source rw) "(assoc evt :adt/variant (:type evt))"))
      (testing "branch bodies are byte-identical"
        (is (str/includes? (:source rw) ":created (str \"made \" (:id evt))"))
        (is (str/includes? (:source rw) ":deleted (str \"gone \" (:id evt))"))))
    (is (= #{"acme.events.describe.adt" "hive-dsl.adt"}
           (into #{} (comp (filter #(= :add-require (:op %))) (map :ns)) ops)))
    (testing "the sum ns is generated, not inserted into an existing file"
      (is (empty? (filter #(= :insert-form (:op %)) ops))))))

(deftest rewrite-refuses-what-it-cannot-keep-closed
  (testing "a default branch"
    (is (= :formula/ladder-has-default
           (:error (rewrites/adt-case-source open-source :type [:created :deleted]
                                             "adt" "DescribeKind" "dsl-adt")))))
  (testing "a variant the ladder never answered"
    (is (= :formula/variants-not-closed
           (:error (rewrites/adt-case-source closed-source :type
                                             [:created :deleted :moved]
                                             "adt" "DescribeKind" "dsl-adt")))))
  (testing "a different discriminator"
    (is (= :formula/no-ladder
           (:error (rewrites/adt-case-source closed-source :kind [:created :deleted]
                                             "adt" "DescribeKind" "dsl-adt")))))
  (testing "unparsable source"
    (is (r/err? (rewrites/adt-case-source "(defn (" :type [:a] "adt" "T" "d")))))

(def ^:private bindings
  {:base-ns "acme.events.describe"
   :base-path "acme/events/describe"
   :adt-name 'DescribeKind
   :discriminator :type
   :variants [{:key :created :fields {:id :string}} {:key :deleted}]})

(deftest generated-namespaces-render-clean
  (let [rows (get-in (entry) [:blueprint :nses])
        out  (into {}
                   (map (fn [row]
                          [(:slot row)
                           (:ok (emit/render-ns row {:bindings bindings
                                                     :mode :greenfield}))]))
                   rows)]
    (doseq [[slot rendered] out]
      (is (some? rendered) (str slot " must render"))
      (is (empty? (emit/hygiene-lint (:source rendered))) (str slot)))
    (is (str/includes? (:source (:adt out)) "[:created {:id string?}]"))
    (is (str/includes? (:source (:adt out)) ":deleted)"))
    (golden/assert-golden "test/golden/formulas/adt_sum/adt.edn"
                          (:source (:adt out)))
    (golden/assert-golden "test/golden/formulas/adt_sum/adt_test.edn"
                          (:source (:adt-test out)))))

(deftest rewritten-source-expands-under-the-real-adt-case
  (let [adt-src (:source (:ok (emit/render-ns
                               (first (get-in (entry) [:blueprint :nses]))
                               {:bindings (assoc bindings :base-ns "acme.events.describe"
                                                 :variants [{:key :created}
                                                            {:key :deleted}])
                                :mode :greenfield})))
        rewritten (:ok (rewrites/adt-case-source closed-source :type
                                                 [:created :deleted]
                                                 "adt" "DescribeKind" "dsl-adt"))
        ns-sym 'acme.events.describe.adt-sum-probe]
    (binding [*ns* (create-ns ns-sym)]
      (refer-clojure)
      (load-string adt-src)
      (alias 'dsl-adt (the-ns 'hive-dsl.adt))
      (alias 'adt (the-ns 'acme.events.describe.adt))
      (load-string rewritten)
      (let [f (ns-resolve *ns* 'describe)]
        (is (= "made 7" (f {:type :created :id 7})))
        (is (= "gone 7" (f {:type :deleted :id 7})))))))

(deftest registration-surface
  (is (= :hive.formula/smell.adt-sum (get (rules/variants) :adt-sum)))
  (is (contains? (rules/binds) :adt-sum/ladder->bindings))
  (is (rewrites/known? :hive.formula.rewrite/adt-sum))
  (is (= :defadt (:mechanism (entry))))
  (is (r/err? (binds/ladder->adt-bindings {:kind :adt-sum :qn "a.b/f"}))))

(hst/deftrifecta-from-schema adt-ladder-binds
  hive-carto.cartography.formulas.binds/ladder->adt-bindings
  {:in       :hive.formula/smell.adt-sum
   :out      [:or [:map [:ok :any]] [:map [:error :qualified-keyword]]]
   :contract true
   :num-tests 100
   :mutation false})
