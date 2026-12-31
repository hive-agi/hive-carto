;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.core-trifecta-test
  "Trifecta-style composition test for `suggest-extraction` core orchestration.

   Goal
   ----
   Prove DIP: `core/suggest-extraction` depends only on the four
   `protocols/make-*` multimethod registries and never reaches into concrete
   clusterer / scorer / ranker / namer namespaces. If callers supply their
   own reify-based impls via test-only defmethods, the pipeline MUST compose
   them without touching the production defmethod registrations.

   Mock approach
   -------------
   We use the `defmethod`-register-then-remove pattern (option (a) from the
   task brief). Each test registers a dispatch value under a `:mock-*`
   keyword that points at a `reify`'d protocol impl, runs the assertion,
   and unconditionally `remove-method`s the tag in a `finally` so the
   defmulti registry is never polluted across tests. Extending core to
   accept pre-instantiated impls (option (b)) would widen the
   `suggest-extraction` signature beyond spec, so we prefer the registry
   dance.

   Graph isolation
   ---------------
   `graph/build-intra-ns-graph` talks to the KG. Every test stubs it with
   `with-redefs` so the orchestration layer is exercised under a
   deterministic synthetic `{:nodes :edges}` payload."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.artisan.carto.suggest.core :as core]
            [hive-carto.artisan.carto.suggest.graph :as graph]
            [hive-carto.artisan.carto.suggest.protocols :as p]
            ;; Required for the :defaults test — loads the baseline
            ;; defmethods without forcing core.clj to require them.
            hive-carto.artisan.carto.suggest.clusterers.connected
            hive-carto.artisan.carto.suggest.scorers.coupling
            hive-carto.artisan.carto.suggest.rankers.simple
            hive-carto.artisan.carto.suggest.namers.prefix))

;; =============================================================================
;; Mock registration helper
;; =============================================================================

(defn- with-mock-impls
  "Register each `mock` in `mocks` under its `:tag` in the appropriate
   `make-*` multimethod for the duration of `f`, then unconditionally
   remove them in a `finally`.

   `mocks` is a seq of `{:kind :clusterer/:scorer/:ranker/:namer
                         :tag  <dispatch-keyword>
                         :inst <protocol-impl-instance>}`.

   Registering then removing keeps the production registry pristine
   between tests — critical because `defmulti` state is global to the JVM."
  [mocks f]
  (try
    (doseq [{:keys [kind tag inst]} mocks]
      (case kind
        :clusterer (defmethod p/make-clusterer tag [_] inst)
        :scorer    (defmethod p/make-scorer    tag [_] inst)
        :ranker    (defmethod p/make-ranker    tag [_] inst)
        :namer     (defmethod p/make-namer     tag [_] inst)))
    (f)
    (finally
      (doseq [{:keys [kind tag]} mocks]
        (case kind
          :clusterer (remove-method p/make-clusterer tag)
          :scorer    (remove-method p/make-scorer    tag)
          :ranker    (remove-method p/make-ranker    tag)
          :namer     (remove-method p/make-namer     tag))))))

;; =============================================================================
;; Reify factories — one per protocol
;; =============================================================================

(defn- fixed-clusterer
  "Clusterer that ignores graph/opts and emits a fixed seq of qn sets."
  [clusters]
  (reify p/IGraphClusterer
    (cluster [_ _graph _opts] clusters)))

(defn- identity-scorer
  "Scorer that returns the same 4-core metrics map regardless of inputs.
   All values are the `:size` of the incoming cluster so rank order is
   trivially the cluster size — useful for asserting pipeline flow."
  []
  (reify p/IClusterScorer
    (score [_ cluster _graph]
      {:cohesion 1.0 :coupling 0.0 :conductance 0.0 :size (count cluster)})))

(defn- passthrough-ranker
  "Ranker that preserves input order and applies only the `:limit` trim."
  []
  (reify p/IClusterRanker
    (rank [_ scored {:keys [limit]}]
      (if limit (vec (take limit scored)) (vec scored)))))

(defn- constant-namer
  "Namer that returns a constant string regardless of qns/ctx."
  [name-str]
  (reify p/INameSuggester
    (suggest-name [_ _qns _ctx] name-str)))

;; =============================================================================
;; Shared synthetic graph — stubbed in for every test
;; =============================================================================

(def ^:private sample-graph
  "Six-node graph used by every test in place of the real KG-backed
   `build-intra-ns-graph` output. The edge set is intentionally minimal —
   the mock clusterer ignores it anyway, but keeping it non-empty makes
   the shape realistic for scorers that DO inspect edges."
  {:nodes #{"foo.a/one" "foo.a/two" "foo.a/three"
            "foo.a/four" "foo.a/five" "foo.a/six"}
   :edges #{["foo.a/one"   "foo.a/two"]
            ["foo.a/two"   "foo.a/three"]
            ["foo.a/four"  "foo.a/five"]
            ["foo.a/five"  "foo.a/six"]}})

;; =============================================================================
;; 1. Basic composition
;; =============================================================================

(deftest basic-composition-runs-all-four-stages
  (testing "2-cluster mock + identity scorer + passthrough ranker + constant namer"
    (let [clusters [#{"foo.a/one" "foo.a/two" "foo.a/three"}
                    #{"foo.a/four" "foo.a/five" "foo.a/six"}]
          mocks [{:kind :clusterer :tag :mock-basic :inst (fixed-clusterer clusters)}
                 {:kind :scorer    :tag :mock-basic :inst (identity-scorer)}
                 {:kind :ranker    :tag :mock-basic :inst (passthrough-ranker)}
                 {:kind :namer     :tag :mock-basic :inst (constant-namer "foo.a.extracted")}]]
      (with-redefs [graph/build-intra-ns-graph (constantly sample-graph)]
        (with-mock-impls mocks
          (fn []
            (let [result (core/suggest-extraction
                          {:ns        "foo.a"
                           :clusterer {:type :mock-basic}
                           :scorer    {:type :mock-basic}
                           :ranker    {:type :mock-basic}
                           :namer     {:type :mock-basic}})]
              (is (vector? result) "success path returns a vector")
              (is (= 2 (count result)) "passthrough ranker preserves 2 clusters")
              (is (every? #(= "foo.a.extracted" (:target-ns %)) result)
                  "constant namer populates :target-ns on every candidate")
              (is (every? #(contains? % :metrics) result)
                  "identity scorer output is attached as :metrics")
              (is (every? #(contains? % :qns) result)
                  ":qns is preserved from the clusterer output"))))))))

;; =============================================================================
;; 2. :limit trimming
;; =============================================================================

(deftest limit-option-caps-ranker-output
  (testing "5 clusters emitted by clusterer, :limit 2 -> 2 candidates"
    (let [clusters [#{"foo.a/one"}
                    #{"foo.a/two"}
                    #{"foo.a/three"}
                    #{"foo.a/four"}
                    #{"foo.a/five"}]
          mocks [{:kind :clusterer :tag :mock-limit :inst (fixed-clusterer clusters)}
                 {:kind :scorer    :tag :mock-limit :inst (identity-scorer)}
                 {:kind :ranker    :tag :mock-limit :inst (passthrough-ranker)}
                 {:kind :namer     :tag :mock-limit :inst (constant-namer "foo.a.x")}]]
      (with-redefs [graph/build-intra-ns-graph (constantly sample-graph)]
        (with-mock-impls mocks
          (fn []
            (let [result (core/suggest-extraction
                          {:ns        "foo.a"
                           :limit     2
                           :clusterer {:type :mock-limit}
                           :scorer    {:type :mock-limit}
                           :ranker    {:type :mock-limit}
                           :namer     {:type :mock-limit}})]
              (is (= 2 (count result))
                  ":limit 2 must trim 5 clusters to 2"))))))))

;; =============================================================================
;; 3. Missing :ns -> {:error :missing-ns}
;; =============================================================================

(deftest missing-ns-short-circuits-before-impl-instantiation
  (testing "blank :ns returns {:error :missing-ns} without building graph"
    (let [built? (atom false)]
      (with-redefs [graph/build-intra-ns-graph
                    (fn [& _] (reset! built? true) sample-graph)]
        (let [result (core/suggest-extraction {:ns ""})]
          (is (= {:error :missing-ns} result))
          (is (false? @built?)
              "graph must not be built when :ns validation fails"))))))

;; =============================================================================
;; 4. Unknown :type -> {:error :unknown-algorithm ...}
;; =============================================================================

(deftest unknown-clusterer-type-returns-unknown-algorithm
  (testing "clusterer :type not in the registry returns :unknown-algorithm sentinel"
    ;; No mocks registered — the defmulti should throw IAE on dispatch,
    ;; core.clj is expected to translate it into the sentinel map.
    (with-redefs [graph/build-intra-ns-graph (constantly sample-graph)]
      (let [result (core/suggest-extraction
                    {:ns        "foo.a"
                     :clusterer {:type :does-not-exist}})]
        (is (= {:error  :unknown-algorithm
                :detail {:kind :clusterer :type :does-not-exist}}
               result))))))

;; =============================================================================
;; 5. Defaults apply when no algo config is passed
;;
;; This exercises the OTHER half of DIP — core must pick up whichever
;; defmethods were loaded by the `:require` forms in the ns prelude, not
;; anything it hard-codes. The sample-graph has two clear components
;; ({one,two,three} / {four,five,six}) so `connected-components` with
;; default bounds emits at least one cluster and the full pipeline runs
;; without error.
;; =============================================================================

(deftest defaults-applied-when-algo-config-omitted
  (testing "omitted algo config falls back to the baseline registered defmethods"
    (with-redefs [graph/build-intra-ns-graph (constantly sample-graph)]
      (let [result (core/suggest-extraction
                    {:ns       "foo.a"
                     :min-size 3
                     :max-size 6})]
        (is (vector? result) "defaults path returns a vector (not an error sentinel)")
        (is (not (and (map? result) (:error result)))
            "defaults must not produce an :error map")
        (is (every? #(contains? % :qns) result))
        (is (every? #(contains? % :metrics) result))
        (is (every? (comp string? :target-ns) result)
            "default namer must populate :target-ns as a string")))))

(deftest nil-valued-size-knobs-get-defaults
  (testing "explicit nil :limit/:min-size/:max-size behave as defaults, not unbounded
            (the MCP handler always passes the keys - kanban 20260722130005)"
    (let [seen (atom nil)
          clusterer (reify p/IGraphClusterer
                      (cluster [_ _ opts] (reset! seen opts) []))]
      (with-redefs [hive-carto.artisan.carto.suggest.graph/build-intra-ns-graph
                    (fn [_ _] {:nodes #{} :edges #{}})]
        (core/suggest-extraction {:ns "x.y" :scope "p"
                                  :clusterer-impl clusterer
                                  :limit nil :min-size nil :max-size nil}))
      (is (= {:min-size 3 :max-size 12} @seen)
          "nil size knobs must resolve to the documented defaults"))))
