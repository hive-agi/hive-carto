;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.data-scan-trifecta-test
  "deftrifecta for the data-defined recipe interpreter
   (`cartography.recipes.data-scan/scan-source`).

   Subject: `run-scan` — 2-arg adapter `(source-str, spec) → hit-vec`.

   Facets:
     - Golden: 5 representative shapes pinned to EDN snapshot.
       * no-match          → []
       * single-match      → 1 hit, captures bound, new-body rendered
       * multiple-matches  → 2 hits, each independent
       * guard-skip        → [] (whole-file skip via :ns-not-in)
       * no-rewrite        → 1 hit, :new-body nil (scan-only mode)
     - Property: scan-source is total (never throws) and always returns
       a vector for any source string + arbitrary pattern.
     - Mutation: kills that produce wrong-shape output fail the contract.

   The `:xf` projection drops `:line/:col/:file/:suggestion :pattern/:template`
   from each hit so the snapshot is stable across rewrite-clj position
   tracking changes — golden test pins the load-bearing pair `:old-body-str`
   + `:suggestion :new-body`."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.recipes.data-scan :as ds]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Subject under test
;; =============================================================================

(defn run-scan
  "Adapter: invoke `scan-source` and coerce to vector.
   Used as the deftrifecta subject so mutations that rebind this var
   propagate through every facet."
  [source spec]
  (vec (ds/scan-source source spec)))

;; =============================================================================
;; Golden projection — keep only the load-bearing keys
;; =============================================================================

(defn- project-hit
  [h]
  {:old (:old-body-str h)
   :new (-> h :suggestion :new-body)})

(defn- project-hits
  [hits]
  (mapv project-hit hits))

;; =============================================================================
;; Property generator — (source, spec) tuples
;; =============================================================================

(def ^:private gen-source
  ;; Sources may or may not contain (foo N) sites. The pattern is fixed
  ;; so the property is: scan-source is total; never throws.
  (gen/elements
   ["(ns a) (defn f [] (foo 1))"
    "(ns a) (defn f [] (foo 1) (foo 2))"
    "(ns a) (defn f [] 42)"
    "(ns a) (defn f [] (bar 1))"
    "(ns a) (defn f [] (foo 1) (bar 2) (foo 3))"
    "" ; empty
    "not even valid clojure {{{ "
    "(ns a)"]))

(def ^:private gen-spec
  (gen/elements
   [{:where {:pattern '(foo ?x)} :to '(bar ?x)}
    {:where {:pattern '(foo ?x)}} ; no :to — scan-only
    {:where {:pattern 'never-matches}} ; degenerate
    {:where {:pattern '(foo ?x)
             :guard   {:ns-in #{"a"}}}
     :to    '(bar ?x)}
    {:where {:pattern '(foo ?x)
             :guard   {:ns-not-in #{"a"}}}
     :to    '(bar ?x)}]))

(def ^:private gen-source+spec
  (gen/tuple gen-source gen-spec))

;; =============================================================================
;; Trifecta — golden + property + mutation
;; =============================================================================

(deftrifecta data-scan-contract
  hive-carto.cartography.recipes.data-scan-trifecta-test/run-scan
  {:golden-path "test/golden/cartography/recipes/data-scan.edn"
   :apply?      true
   :cases
   {:no-match
    ["(ns x) (defn f [] 42)"
     {:where {:pattern '(swap! ?a ?b)} :to '(reset-vals! ?a ?b)}]

    :single-match
    ["(ns x) (defn f [] (swap! a (fn [_] 1)))"
     {:where {:pattern '(swap! ?a (fn [_] ?expr))}
      :to    '(reset-vals! ?a ?expr)}]

    :multiple-matches
    ["(ns x) (swap! a (fn [_] 1)) (swap! b (fn [_] 2))"
     {:where {:pattern '(swap! ?a (fn [_] ?expr))}
      :to    '(reset-vals! ?a ?expr)}]

    :guard-skip
    ["(ns excluded) (swap! a (fn [_] 1))"
     {:where {:pattern '(swap! ?a (fn [_] ?expr))
              :guard   {:ns-not-in #{"excluded"}}}
      :to    '(reset-vals! ?a ?expr)}]

    :no-rewrite
    ["(ns x) (defn f [] (foo 1))"
     {:where {:pattern '(foo ?x)}}]} ; :to absent → :new-body nil

   :xf            project-hits
   :gen           gen-source+spec
   :pred          vector?
   :num-tests     60
   :mutations     [["always-empty" (fn [& _] [])]
                   ["always-nil"   (fn [& _] nil)]
                   ["bogus-shape"  (fn [_ _] [{:wrong "shape"}])]]})

;; =============================================================================
;; Direct unit assertions — pinning load-bearing edges
;; =============================================================================

(deftest single-match-renders-captures
  (testing "captured ?expr appears in :new-body"
    (let [hits (run-scan
                "(ns x) (defn f [] (swap! a (fn [_] :captured)))"
                {:where {:pattern '(swap! ?a (fn [_] ?expr))}
                 :to    '(reset-vals! ?a ?expr)})]
      (is (= 1 (count hits)))
      (is (= "(reset-vals! a :captured)"
             (-> hits first :suggestion :new-body))
          "?expr capture flows into rendered template"))))

(deftest guard-skip-yields-empty
  (testing ":ns-not-in matching source ns → no hits even when pattern would match"
    (let [hits (run-scan
                "(ns excluded) (swap! a (fn [_] 1))"
                {:where {:pattern '(swap! ?a (fn [_] ?expr))
                         :guard   {:ns-not-in #{"excluded"}}}
                 :to    '(reset-vals! ?a ?expr)})]
      (is (= [] hits)))))

(deftest unparseable-source-does-not-throw
  (testing "totality: malformed source returns [], never throws"
    (is (= [] (run-scan "{{{ malformed"
                        {:where {:pattern '(foo ?x)} :to '(bar ?x)})))))

(deftest scan-without-rewrite-records-nil-new-body
  (testing "spec with no :to → hits with :new-body nil (scan-only mode)"
    (let [hits (run-scan
                "(ns x) (defn f [] (foo 1))"
                {:where {:pattern '(foo ?x)}})] ; :to absent
      (is (= 1 (count hits)))
      (is (nil? (-> hits first :suggestion :new-body))))))
