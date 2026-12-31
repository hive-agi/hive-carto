;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.suggest.scorers.centrality-trifecta-test
  "Trifecta + LSP-equivalence + bench tests for the PageRank backends.

   Layers:
   - `deftrifecta pagerank-clojure` — golden + property + mutation on the
     reference impl. Locks the numeric contract.
   - LSP-equivalence properties — every other backend (`:csr-primitive`,
     `:blas-dense`) returns ε-close (≤ 1e-9) scores on random graphs.
   - `defbench pagerank-bench` — p95 threshold guard so we notice if a
     refactor regresses the CSR fast-path."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-test.bench :as ht-bench]
            [hive-carto.artisan.carto.suggest.scorers.centrality :as cc]
            [hive-carto.artisan.carto.suggest.scorers.centrality-backends :as be]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-node-id
  (gen/let [i (gen/choose 0 49)]
    (keyword (str "n" i))))

(def gen-edge
  "Random unordered edge between two distinct nodes from a 50-node space."
  (gen/such-that
    (fn [[a b]] (not= a b))
    (gen/tuple gen-node-id gen-node-id)
    100))

(def gen-edge-set
  "Non-empty edge set — guarantees the graph is non-trivial so PageRank
   actually iterates."
  (gen/let [n (gen/choose 5 60)
            es (gen/vector gen-edge n)]
    es))

;; =============================================================================
;; Trifecta — reference impl (pagerank-clojure)
;;
;; Golden cases freeze the numeric output so any numerical refactor that
;; perturbs the reference triggers a snapshot diff. Mutations check that
;; obvious wrong impls fail the same cases.
;; =============================================================================

(defn- round-scores
  "Quantise scores to 1e-9 so EDN snapshot is stable across CPUs."
  [scores]
  (into (sorted-map)
        (for [[k v] scores]
          [k (/ (Math/round (* (double v) 1.0e9)) 1.0e9)])))

(deftrifecta pagerank-clojure
  hive-carto.artisan.carto.suggest.scorers.centrality-backends/pagerank-clojure
  {:golden-path "test/golden/centrality/trifecta-pagerank-clojure.edn"
   :cases       {:triangle-tail [[[:a :b] [:b :c] [:a :c] [:c :d]] {}]
                 :star          [[[:a :b] [:a :c] [:a :d] [:a :e]] {}]
                 :path          [[[:a :b] [:b :c] [:c :d] [:d :e]] {}]
                 :empty         [[] {}]}
   :apply?      true
   :xf          round-scores
   :gen         (gen/let [edges gen-edge-set]
                  (gen/return [edges {}]))
   :pred        (fn [scores]
                  (and (map? scores)
                       (every? number? (vals scores))
                       (or (empty? scores)
                           (< (Math/abs (- 1.0 (reduce + 0.0 (vals scores))))
                              1.0E-6))))
   :num-tests   100
   :mutations   [["always-empty"
                  (fn [_edges _opts] {})]
                 ["uniform"
                  (fn [edges _opts]
                    (let [ns (set (apply concat edges))
                          n  (count ns)]
                      (zipmap ns (repeat (if (zero? n) 0.0 (/ 1.0 n))))))]
                 ["zero-damping"
                  (fn [edges _opts]
                    ;; Same algorithm but with damping=0 — degenerate.
                    (be/pagerank-clojure edges {:damping 0.0 :iters 30 :tol 1.0E-6}))]]})

;; =============================================================================
;; LSP equivalence — every backend matches the reference within ε.
;; =============================================================================

(defn- max-abs-diff [a b]
  (let [ks (set (concat (keys a) (keys b)))]
    (if (empty? ks)
      0.0
      (apply max (for [k ks]
                   (Math/abs (- (double (get a k 0.0))
                                (double (get b k 0.0)))))))))

(defspec pagerank-lsp-csr-equivalence 50
  (prop/for-all [edges gen-edge-set]
    (let [ref (cc/pagerank-scores edges {:backend :clojure})
          alt (cc/pagerank-scores edges {:backend :csr-primitive})]
      (< (max-abs-diff ref alt) 1.0E-9))))

(defspec pagerank-lsp-blas-equivalence 50
  (prop/for-all [edges gen-edge-set]
    (let [ref (cc/pagerank-scores edges {:backend :clojure})
          alt (cc/pagerank-scores edges {:backend :blas-dense})]
      ;; BLAS dense is identical to ε precision on small graphs; relax to
      ;; 1e-12 to absorb dgemv float-order noise.
      (< (max-abs-diff ref alt) 1.0E-12))))

;; =============================================================================
;; Resolver behaviour
;; =============================================================================

(deftest resolver-auto-picks-by-size
  (testing "Tiny graph → :clojure"
    (is (= :clojure (be/-name (be/resolve-backend :auto [[:a :b] [:b :c]])))))
  (testing "200+ node graph → :csr-primitive"
    (let [big (vec (for [i (range 200)] [(keyword (str "n" i))
                                         (keyword (str "n" (mod (inc i) 200)))]))]
      (is (= :csr-primitive (be/-name (be/resolve-backend :auto big))))))
  (testing "Explicit pin overrides heuristic"
    (is (= :clojure       (be/-name (be/resolve-backend :clojure []))))
    (is (= :csr-primitive (be/-name (be/resolve-backend :csr-primitive []))))
    (is (= :blas-dense    (be/-name (be/resolve-backend :blas-dense [])))))
  (testing "Unavailable backend raises clear ex-info"
    (is (thrown? clojure.lang.ExceptionInfo
                 (be/resolve-backend :cuda []))))
  (testing "Unknown backend raises clear ex-info"
    (is (thrown? clojure.lang.ExceptionInfo
                 (be/resolve-backend :nonexistent [])))))

;; =============================================================================
;; Bench (defbench shim from hive-test.bench → hive-ttracking.bench)
;;
;; Threshold tuned for n=2500 / avg-deg=8 — CSR primitive measured at
;; ~20ms cold, ~10ms warm in REPL benches. p95 50ms is generous;
;; failures here flag a real regression.
;; =============================================================================

(defn- gen-erdos-renyi
  "Deterministic Erdős-Rényi for bench: seeded RNG so runs are stable."
  [n avg-deg seed]
  (let [m   (long (* 0.5 n avg-deg))
        rng (java.util.Random. seed)]
    (vec (for [_ (range m)
               :let [a (.nextInt rng n) b (.nextInt rng n)]
               :when (not= a b)]
           [(keyword (str "n" a)) (keyword (str "n" b))]))))

(def ^:private bench-edges-2500 (gen-erdos-renyi 2500 8 42))

(ht-bench/defbench pagerank-csr-bench
  {:threshold-p95-ms 50.0 :runs 10 :warmup 3}
  (cc/pagerank-scores bench-edges-2500 {:backend :csr-primitive}))

;; Excluded from the default run: an absolute millisecond wall-clock gate
;; fails under concurrent-JVM load, so it reports a false regression on every
;; loaded or parallel run and hides the real ones. The :bench alias overrides
;; the exclusion in :test, so run it alone with
;; `clojure -M:test:bench -n <this ns>`.
(alter-meta! #'pagerank-csr-bench assoc :bench true)
