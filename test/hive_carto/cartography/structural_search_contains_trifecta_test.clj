(ns hive-carto.cartography.structural-search-contains-trifecta-test
  "`(?contains template)`: unit, property, and the engine/registry projection."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.patterns.builtin :as builtin]
            [hive-carto.cartography.patterns.engine :as engine]
            [hive-carto.cartography.patterns.system]
            [hive-carto.cartography.structural-search :as ss]
            [hive-system.pattern.core :as pattern]
            [rewrite-clj.zip :as z]))

(defn- match [pat src]
  (ss/match-pattern pat (z/of-string src)))

;;; unit

(deftest contains-finds-a-descendant-at-any-depth
  (is (= {:bindings {:x "1"}} (match '(?contains (inc ?x)) "(a (b [c (inc 1)]))")))
  (is (= {:bindings {:x "1"}} (match '(?contains (inc ?x)) "(inc 1)"))
      "the form itself counts")
  (is (nil? (match '(?contains (inc ?x)) "(a (b [c (dec 1)]))"))))

(deftest contains-binds-the-first-match-depth-first
  (is (= {:bindings {:x "1"}} (match '(?contains (inc ?x)) "(do (inc 1) (inc 2))")))
  (is (= {:bindings {:x "(inc 2)"}} (match '(?contains (inc ?x)) "(inc (inc 2))"))))

(deftest contains-composes-with-segments-and-matchers
  (let [pat '(when (?contains (?re "ready\\?" ?probe)) _& (?contains (register! ?&args)) _&)]
    (is (= {:bindings {:probe "(bridge-ready?)" :args ":a :b"}}
           (match pat "(when (bridge-ready?) (log 1) (do (register! :a :b)))")))
    (is (nil? (match pat "(when (bridge-ready?) (log 1))")))
    (is (nil? (match pat "(when (x) (register! :a))")))))

(deftest contains-on-a-leaf-tests-only-the-leaf
  (is (= {:bindings {}} (match '(?contains (?re "ready")) "ready?")))
  (is (nil? (match '(?contains foo) "bar"))))

(deftest a-list-headed-by-contains-with-other-arity-stays-positional
  (is (= {:bindings {:contains "?contains"}} (match '(?contains a b) "(?contains a b)")))
  (is (nil? (match '(?contains a b) "(x (?contains a b))"))))

(deftest explain-pattern-describes-contains
  (is (str/includes? (ss/explain-pattern '(?contains (inc ?x))) "?contains"))
  (is (str/includes? (ss/explain-pattern '(?contains (inc ?x))) "(inc ...)")))

;;; property

(def ^:private gen-leaf (gen/elements '[a b c 1 2 :k "s"]))

(def ^:private gen-form
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of [(gen/fmap #(apply list %) (gen/vector inner 0 4))
                  (gen/vector inner 0 3)]))
   gen-leaf))

(defn- subforms [form] (tree-seq coll? seq form))

(defspec contains-agrees-with-a-subform-walk 100
  (prop/for-all [form gen-form
                 needle gen-leaf]
    (= (boolean (match (list '?contains needle) (pr-str form)))
       (boolean (some #{needle} (subforms form))))))

(defspec wrapping-preserves-a-contains-match 100
  (prop/for-all [form gen-form
                 needle gen-leaf
                 wraps (gen/vector (gen/elements [:list :vector]) 0 3)]
    (let [wrapped (reduce (fn [f w] (if (= w :list) (list 'w f) ['w f])) form wraps)
          pat     (list '?contains needle)]
      (= (boolean (match pat (pr-str form)))
         (boolean (match pat (pr-str wrapped)))))))

;;; projection: engine + registered library

(def ^:private pre-fix-gate
  "(defn init! []
     (let [bridge-ready? (cider/ensure-loaded!)]
       (when bridge-ready?
         (cider-tool/contribute! registry))))")

(def ^:private ungated
  "(defn init! []
     (cider-tool/contribute! registry)
     (when (cider/ready?) (log/info \"up\")))")

(deftest engine-reports-captures-inside-contains-as-groups
  (is (= [:probe :args]
         (engine/template-captures '(when (?contains (?re "x" ?probe)) (?contains (f ?&args)))))))

(deftest addon-probe-gate-is-a-registered-carto-pattern
  (is (some #(= :addon-probe-gate (:key %)) builtin/builtins))
  (testing "detects the gate even through a let-bound probe name"
    (is (= {:ok true} (pattern/match? :carto/addon-probe-gate pre-fix-gate)))
    (is (= [["bridge-ready?" "cider-tool/contribute!"]]
           (mapv :match/groups (:ok (pattern/scan :carto/addon-probe-gate pre-fix-gate))))))
  (testing "an unconditional registration is not a gate"
    (is (= {:ok false} (pattern/match? :carto/addon-probe-gate ungated)))))
