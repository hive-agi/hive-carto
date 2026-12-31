;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query.datalog-json-faithful-test
  "Trifecta (golden + property + mutation) + property coverage for
   `query.datalog/json-faithful-results` — the projection applied at the
   carto datalog MCP emit boundary.

   The bug it guards: `clojure.data.json/write-str` renders keyword *values*
   via `name`, so :kg-edge/relation serializes to \"relation\" and distinct
   attributes that share a name (:kg-edge/project-id vs
   :carto-snippet/project-id) collapse to one indistinguishable string. That
   makes carto datalog JSON results lossy and ambiguous for schema discovery.
   json-faithful-results stringifies every keyword/symbol leaf to its full
   printed form so namespaces survive the JSON boundary verbatim.

   Centerpiece: `deftrifecta` (hive-test) — golden snapshots lock the exact
   render, the property facet asserts no keyword/symbol leaf ever survives,
   and the mutation facet proves the lossy `name`-based render (the original
   bug) is killed by the golden cases. Supplementary defprops cover the
   round-trip and the no-collapse / injectivity invariant a single-input
   for-all can't express."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.edn :as edn]
            [clojure.data.json :as json]
            [clojure.walk :as walk]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-test.properties :refer [defprop-roundtrip defprop-idempotent]]
            [hive-carto.cartography.query.datalog :as cq]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn json-safe-leaves?
  "True iff `x` contains no keyword/symbol leaf — i.e. nothing
   clojure.data.json could silently flatten via `name`."
  [x]
  (let [bad (volatile! false)]
    (walk/postwalk
     (fn [y] (when (or (keyword? y) (symbol? y)) (vreset! bad true)) y)
     x)
    (not @bad)))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-kw
  "Plain and namespaced keywords (the values that collapse under `name`)."
  (gen/one-of [gen/keyword gen/keyword-ns]))

(def gen-leaf
  (gen/one-of [gen-kw
               gen/symbol
               gen/symbol-ns
               gen/string-alphanumeric
               gen/small-integer
               gen/boolean
               (gen/return nil)]))

(def gen-result
  "Datalog-result-shaped structures: nested vectors of tuples and the
   occasional pull-map, with mixed leaves."
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of [(gen/vector inner 0 4)
                  (gen/map gen-kw inner)]))
   gen-leaf))

;; =============================================================================
;; Golden cases — canonical carto datalog result shapes
;; =============================================================================

(def cases
  "label -> input. The render of each input is snapshotted; the mutation
   facet replays these to prove the lossy `name` render is killed."
  {:plain-relation-value   :depends-on
   :ns-attribute           :kg-edge/relation
   ;; the exact collision the bug merged: same name, different namespace
   :collide-edge-pid       :kg-edge/project-id
   :collide-snippet-pid    :carto-snippet/project-id
   :relation-histogram     [[:depends-on 2] [:implements 1]]
   :attribute-row          [:kg-edge/relation :kg-edge/from :kg-edge/to]
   :scalar-count           7
   :string-passthrough     "relation"
   :symbol-leaf            (symbol "a" "foo")
   :nil-scalar             nil
   :mixed-tuple            [["a/foo" :kg-edge/from] ["b/bar" :kg-edge/to]]})

;; =============================================================================
;; Trifecta: golden + property + mutation
;; =============================================================================

(deftrifecta json-faithful-results
  cq/json-faithful-results
  {:golden-path "test/golden/cartography/datalog-json-faithful.edn"
   :cases       cases

   ;; property: the output is ALWAYS json-safe — no keyword/symbol leaf
   ;; survives, for any nested datalog result.
   :gen         gen-result
   :pred        json-safe-leaves?
   :num-tests   300

   ;; mutation: each broken render must mismatch the golden snapshot.
   ;; "name-collapses-namespace" IS the original bug — it must be killed.
   :mutations   [["name-collapses-namespace"
                  (fn [r] (walk/postwalk #(if (keyword? %) (name %) %) r))]
                 ["identity-leaves-keywords" identity]
                 ["drops-leading-colon"
                  (fn [r] (walk/postwalk #(if (keyword? %) (subs (str %) 1) %) r))]
                 ["nukes-everything" (constantly nil)]]})

;; =============================================================================
;; Supplementary properties (beyond a single-input for-all)
;; =============================================================================

;; Round-trip: a keyword survives the projection AND a full JSON encode/decode,
;; recoverable verbatim — namespace intact.
(defprop-roundtrip faithful-keyword-edn-roundtrip
  cq/json-faithful-results
  edn/read-string
  gen-kw
  {:num-tests 300})

(defspec faithful-survives-full-json-roundtrip 300
  (prop/for-all [kw gen-kw]
    (= kw (-> kw
              cq/json-faithful-results
              json/write-str
              json/read-str
              edn/read-string))))

;; No-collapse / injectivity: the crux. Two keywords render to the same string
;; IFF they are equal — so :kg-edge/project-id and :carto-snippet/project-id
;; (and any */name pair) stay distinct, unlike `name`.
(defspec faithful-no-namespace-collapse 400
  (prop/for-all [a gen-kw
                 b gen-kw]
    (= (= a b)
       (= (cq/json-faithful-results a)
          (cq/json-faithful-results b)))))

;; Idempotent on already-rendered (string) leaves — re-projecting a safe
;; structure is a no-op (postwalk over strings returns them unchanged).
(defprop-idempotent faithful-idempotent-on-strings
  cq/json-faithful-results
  (gen/recursive-gen (fn [inner] (gen/vector inner 0 4)) gen/string-alphanumeric)
  {:num-tests 200})

;; =============================================================================
;; Regression witness: document the exact collision the fix prevents
;; =============================================================================

(deftest name-render-collision-is-prevented
  (testing "the lossy baseline (`name`) collapses distinct attributes"
    (is (= (name :kg-edge/project-id) (name :carto-snippet/project-id))
        "both render to \"project-id\" under name — ambiguous"))
  (testing "json-faithful-results keeps them distinct and EDN-readable"
    (let [a (cq/json-faithful-results :kg-edge/project-id)
          b (cq/json-faithful-results :carto-snippet/project-id)]
      (is (not= a b))
      (is (= ":kg-edge/project-id" a))
      (is (= ":carto-snippet/project-id" b))
      (is (= :kg-edge/project-id (edn/read-string a))))))
