;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.implement-protocol-methods-test
  "protocol-impl-gap -> `:implement-protocol-methods`, the first projection
   that GENERATES code into an existing form.

   Every earlier brownfield formula replaced a form wholesale or moved a
   token. This one has to put new methods INSIDE a defrecord, next to the
   right protocol, reproducing arglists it did not write.

   Contracts pinned here:
   - the stub's arglist is the PROTOCOL's, verbatim, one stub per arity
   - the body throws: an implementation cannot be invented, so the patch is
     a scaffold that fails loud, never a silent wrong answer
   - stubs land in the section of the protocol they belong to, not at the end
     of the form — an impl may satisfy several protocols
   - an aliased or fully-qualified protocol marker still resolves
   - `extend-protocol` matches no rule: several types, no unambiguous owner"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-carto.cartography.detectors.protocol-impl-gap :as pig]
            [hive-carto.cartography.formulas.all]
            [hive-carto.cartography.formulas.binds :as binds]
            [hive-carto.cartography.formulas.hydrate :as hydrate]
            [hive-carto.cartography.formulas.plan :as plan]
            [hive-carto.cartography.formulas.registry :as registry]
            [hive-carto.cartography.formulas.rewrites :as rewrites]
            [hive-carto.cartography.formulas.rules :as rules]
            [hive-spi.schema.registry :as reg]
            [malli.core :as m]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private target-qn "acme.store/PgStore")
(def ^:private target-file "src/acme/store.clj")
(def ^:private protocol-qn "acme.port/IStore")

(def impl-source
  (str "(defrecord PgStore [conn]\n"
       "  port/IStore\n"
       "  (-get [this k] (get @conn k)))"))

(def two-protocol-source
  (str "(defrecord PgStore [conn]\n"
       "  port/IStore\n"
       "  (-get [this k] (get @conn k))\n"
       "\n"
       "  port/ICloseable\n"
       "  (-close [this] nil))"))

(defn- row
  ([] (row {}))
  ([overrides]
   (merge {:qn                 target-qn
           :file               target-file
           :line               12
           :protocol-qn        protocol-qn
           :impl-form-type     "defrecord"
           :missing-signatures {"-put" ["[this k v]"]}
           :method-count       2
           :reason             "1/2 method missing …"
           :confidence         0.95}
          overrides)))

(defn- smell
  ([] (smell {}))
  ([overrides] (merge (pig/row->smell (row)) overrides)))

(defn- hydrated
  ([] (hydrated (smell) impl-source))
  ([s source] (hydrate/hydrate s (constantly {:source source :args '[this]}))))

(use-fixtures :each
  (fn [t] (try (t) (finally (hydrate/unregister-fetcher!)))))

;; =============================================================================
;; p1 — the generated stub
;; =============================================================================

(deftest a-stub-reproduces-the-arglist-and-throws
  (let [s (rewrites/stub-method-source "-put" "IStore" "[this k v]")]
    (is (str/starts-with? s "(-put [this k v]"))
    (is (str/includes? s "not-implemented"))
    (is (str/includes? s ":method \"-put\""))
    (is (str/includes? s ":protocol \"IStore\""))
    (testing "and it is readable Clojure"
      (is (= '-put (first (read-string s))))
      (is (= '[this k v] (second (read-string s)))))))

(deftest one-stub-per-declared-arity
  (let [out  (:ok (rewrites/insert-protocol-methods
                   impl-source "IStore" {"-put" ["[this k]" "[this k v]"]}))
        form (read-string out)
        puts (filter #(and (seq? %) (= '-put (first %))) form)]
    (is (= 2 (count puts)))
    (is (= '#{[this k] [this k v]} (set (map second puts))))))

;; =============================================================================
;; p2 — where the stubs land
;; =============================================================================

(deftest stubs-land-in-their-own-protocols-section
  (let [out  (:ok (rewrites/insert-protocol-methods
                   two-protocol-source "IStore" {"-put" ["[this k v]"]}))
        form (read-string out)
        tail (drop-while #(not= 'port/ICloseable %) form)]
    (is (some? out))
    (testing "the new method precedes the next protocol marker"
      (is (= '[port/ICloseable (-close [this] nil)] (vec tail))))
    (testing "and the existing methods are untouched"
      (is (str/includes? out "(-get [this k] (get @conn k))"))
      (is (str/includes? out "(-close [this] nil)")))))

(deftest the-second-protocol-is-reachable-too
  (let [out  (:ok (rewrites/insert-protocol-methods
                   two-protocol-source "ICloseable" {"-flush" ["[this]"]}))
        form (read-string out)]
    (is (= '-flush (first (last form))))))

(deftest an-unlisted-protocol-is-refused
  (is (= :formula/protocol-marker-not-found
         (:error (rewrites/insert-protocol-methods
                  impl-source "INotHere" {"-put" ["[this k v]"]})))))

(deftest nothing-to-add-and-nothing-to-parse-are-refused
  (is (= :formula/no-missing-signatures
         (:error (rewrites/insert-protocol-methods impl-source "IStore" {}))))
  (is (= :formula/unparsable-target
         (:error (rewrites/insert-protocol-methods
                  "(not a form" "IStore" {"-put" ["[this]"]})))))

;; =============================================================================
;; p3 — the projection and its gates
;; =============================================================================

(deftest row-projects-to-the-closed-variant-and-the-base-smell
  (let [s (pig/row->smell (row))]
    (is (m/validate (reg/schema :hive.formula/smell.protocol-impl-gap) s))
    (is (m/validate (reg/schema :hive.formula/smell) s))
    (is (= :protocol-impl-gap (:kind s)))
    (is (= {"-put" ["[this k v]"]} (:missing-signatures s)))
    (testing "detector-only fields are dropped"
      (is (nil? (:reason s)))
      (is (nil? (:confidence s))))))

(deftest a-gap-with-no-harvested-signatures-is-not-a-candidate
  (is (nil? (pig/row->smell (row {:missing-signatures {}})))
      "a method NAME cannot be generated into a stub")
  (is (nil? (pig/row->smell (row {:impl-form-type "defn"}))))
  (is (nil? (pig/row->smell (row {:protocol-qn nil}))))
  (is (nil? (pig/row->smell (row {:qn nil})))))

(deftest extend-protocol-matches-no-rule
  (is (= :no-match
         (:status (rules/select (hydrated (smell {:impl-form-type "extend-protocol"})
                                          impl-source))))
      "several types in one form — an appended method has no unambiguous owner"))

;; =============================================================================
;; p4 — selection
;; =============================================================================

(deftest a-coordinate-only-row-cannot-bind
  (let [sel (rules/select (smell))]
    (is (= :implement-protocol-methods (:formula sel)))
    (is (= :needs-review (:status sel)))
    (is (= :formula/insufficient-smell (:reason sel)))))

(deftest the-hydrated-row-binds-and-stays-under-review
  (let [sel (rules/select (hydrated))]
    (is (= :implement-protocol-methods (:formula sel)))
    (is (= :protocol-impl-gap->implement-protocol-methods (:rule/id sel)))
    (is (= :brownfield (:mode sel)))
    (is (= :needs-review (:status sel)))
    (is (= 0.7 (:confidence sel)) "the generated bodies THROW — never auto-applied")
    (is (nil? (:reason sel)))
    (is (= {:base-ns  "acme.store"
            :rewrites [{:qn                 target-qn
                        :protocol-qn        protocol-qn
                        :impl-form-type     "defrecord"
                        :missing-signatures {"-put" ["[this k v]"]}}]}
           (:bindings sel)))))

;; =============================================================================
;; p5 — the delta
;; =============================================================================

(defn- shipped-entry
  []
  (:ok (registry/parse-entry
        (slurp (io/resource "carto/formulas/implement_protocol_methods.edn")))))

(defn- plan-of
  [sel]
  (plan/plan (shipped-entry) (select-keys sel [:bindings :mode :facts])))

(deftest the-delta-is-one-whole-form-rewrite
  (let [res   (plan-of (rules/select (hydrated)))
        delta (:ok res)
        op    (first (:ops delta))]
    (is (r/ok? res) (pr-str (:error res)))
    (is (m/validate (reg/schema :hive.formula/delta) delta))
    (is (= 1 (count (:ops delta))))
    (is (= [:rewrite-form target-qn target-file]
           [(:op op) (:qn op) (:file op)]))
    (is (nil? (:at op)) "the impl form HAS a qn — no position address needed")
    (testing "the emitted source carries the stub and still reads"
      (is (str/includes? (:source op) "(-put [this k v]"))
      (is (= 'defrecord (first (read-string (:source op))))))
    (testing "nothing is generated and no edge is claimed"
      (is (empty? (filter #(= :create-ns (:op %)) (:ops delta))))
      (is (= [] (:allowed-new-edges delta))
          "the impl already depends on the protocol it fails to satisfy"))))

(deftest an-impl-that-does-not-list-the-protocol-is-the-strategys-refusal
  (let [sel (rules/select (hydrated (smell) "(defrecord PgStore [conn]\n  Other\n  (-x [this] nil))"))
        res (plan-of sel)]
    (is (r/err? res))
    (is (= :formula/protocol-marker-not-found (:error res)))))

;; =============================================================================
;; p6 — registry surface
;; =============================================================================

(deftest the-projection-is-registered-not-hardcoded
  (is (= :hive.formula/smell.protocol-impl-gap
         (get (rules/variants) :protocol-impl-gap)))
  (is (contains? (rules/binds)
                 :implement-protocol-methods/gap->implement-bindings))
  (is (some #(= :protocol-impl-gap->implement-protocol-methods (:rule/id %))
            (rules/rules)))
  (is (rewrites/known? :hive.formula.rewrite/implement-protocol-methods))
  (testing "the entry names the strategy and generates no namespace"
    (let [entry (shipped-entry)]
      (is (= :hive.formula.rewrite/implement-protocol-methods (:rewrite-fn entry)))
      (is (= [] (get-in entry [:blueprint :nses])))
      (is (= #{:brownfield} (:modes entry)))))
  (testing "the bind-fn is directly addressable and fails closed"
    (is (r/err? (binds/gap->implement-bindings (smell))))
    (is (r/ok? (binds/gap->implement-bindings
                (assoc (smell) :source impl-source))))))
