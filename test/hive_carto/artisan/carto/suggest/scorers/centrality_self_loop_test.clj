;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.suggest.scorers.centrality-self-loop-test
  "LSP regression for self-loop edges across the PageRank backends.

   Pre-2026-05-03 the BLAS+CSR backends double-incremented degree on
   `[a a]` edges (both endpoints decoded to the same idx, both fired
   their increment), and `build-T-buffer` / `build-csr` wrote the
   single (a,a) cell twice. The reference impl `pagerank-clojure`
   uses a set-valued adjacency where `[a a]` collapses to `#{a}` —
   one degree, one matrix cell — so backends diverged on any input
   carrying a loop.

   The trifecta in `centrality-trifecta-test` filters self-loops out
   of its generator (`gen-edge` rejects `(= a b)`), so the bug never
   tripped a test. This namespace re-runs the LSP-equivalence specs
   with a generator that emits self-loops ~25% of the time, plus a
   handful of explicit cases that stress the worst shapes."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-carto.artisan.carto.suggest.scorers.centrality :as cc]))

;; =============================================================================
;; Generators — include self-loops
;; =============================================================================

(def gen-node-id
  (gen/let [i (gen/choose 0 19)]
    (keyword (str "n" i))))

(def gen-edge-with-loops
  "Edge generator that DOES NOT reject `(= a b)`. ~5% loops at uniform."
  (gen/tuple gen-node-id gen-node-id))

(def gen-edge-set-loop-heavy
  "Mix of normal and self-loop edges. ~25% loops by construction —
   high enough that random-100 trials almost always include some."
  (gen/let [n      (gen/choose 5 40)
            base   (gen/vector gen-edge-with-loops n)
            extras (gen/vector
                     (gen/let [k gen-node-id] [k k])
                     0 (max 1 (quot n 4)))]
    (vec (concat base extras))))

;; =============================================================================
;; LSP equivalence under self-loops
;; =============================================================================

(defn- max-abs-diff [a b]
  (let [ks (set (concat (keys a) (keys b)))]
    (if (empty? ks)
      0.0
      (apply max (for [k ks]
                   (Math/abs (- (double (get a k 0.0))
                                (double (get b k 0.0)))))))))

(defspec pagerank-lsp-csr-self-loops 100
  (prop/for-all [edges gen-edge-set-loop-heavy]
    (let [ref (cc/pagerank-scores edges {:backend :clojure})
          alt (cc/pagerank-scores edges {:backend :csr-primitive})]
      (< (max-abs-diff ref alt) 1.0E-9))))

(defspec pagerank-lsp-blas-self-loops 100
  (prop/for-all [edges gen-edge-set-loop-heavy]
    (let [ref (cc/pagerank-scores edges {:backend :clojure})
          alt (cc/pagerank-scores edges {:backend :blas-dense})]
      (< (max-abs-diff ref alt) 1.0E-12))))

;; =============================================================================
;; Explicit shapes — pin the worst cases as concrete deftests so a
;; regression message points at the exact graph that failed.
;; =============================================================================

(defn- ranks-equal? [a b tol]
  (< (max-abs-diff a b) (double tol)))

(deftest single-self-loop-isolated-node
  (testing "[a a] alone — 1 node, all rank concentrates on it across backends"
    (let [edges [[:a :a]]
          r-clj  (cc/pagerank-scores edges {:backend :clojure})
          r-csr  (cc/pagerank-scores edges {:backend :csr-primitive})
          r-blas (cc/pagerank-scores edges {:backend :blas-dense})]
      (is (= #{:a} (set (keys r-clj))) "node :a present")
      (is (ranks-equal? r-clj r-csr  1.0E-9)  ":csr-primitive matches :clojure")
      (is (ranks-equal? r-clj r-blas 1.0E-12) ":blas-dense matches :clojure"))))

(deftest self-loop-plus-edge
  (testing "[a b] + [a a] — was the canonical failing case (deg=3 vs 2)"
    (let [edges [[:a :b] [:a :a]]
          r-clj  (cc/pagerank-scores edges {:backend :clojure})
          r-csr  (cc/pagerank-scores edges {:backend :csr-primitive})
          r-blas (cc/pagerank-scores edges {:backend :blas-dense})]
      (is (= #{:a :b} (set (keys r-clj))))
      (is (ranks-equal? r-clj r-csr  1.0E-9))
      (is (ranks-equal? r-clj r-blas 1.0E-12))
      ;; Sanity: :a should outrank :b (it has the loop, contributing rank
      ;; back to itself + :b reflects only via [a b]).
      (is (> (:a r-clj) (:b r-clj))
          "node with self-loop outranks its neighbour"))))

(deftest multi-self-loop-dedup
  (testing "Repeated [a a] entries collapse to one self-loop in canonical-edges"
    (let [edges [[:a :a] [:a :a] [:a :a] [:b :a]]
          uniq  [[:a :a] [:b :a]]
          r-many (cc/pagerank-scores edges {:backend :csr-primitive})
          r-uniq (cc/pagerank-scores uniq  {:backend :csr-primitive})]
      (is (ranks-equal? r-many r-uniq 1.0E-12)
          "duplicate self-loops do not perturb the result"))))

(deftest self-loop-on-graph-with-cycle
  (testing "Triangle + extra self-loop — every backend agrees"
    (let [edges [[:a :b] [:b :c] [:c :a] [:c :c]]
          r-clj  (cc/pagerank-scores edges {:backend :clojure})
          r-csr  (cc/pagerank-scores edges {:backend :csr-primitive})
          r-blas (cc/pagerank-scores edges {:backend :blas-dense})]
      (is (= #{:a :b :c} (set (keys r-clj))))
      (is (ranks-equal? r-clj r-csr  1.0E-9))
      (is (ranks-equal? r-clj r-blas 1.0E-12)))))

(deftest sums-to-one-with-loops
  (testing "Rank sums to ~1.0 even when input is loop-heavy"
    (let [edges [[:a :a] [:b :b] [:c :c] [:a :b] [:b :c]]]
      (doseq [backend [:clojure :csr-primitive :blas-dense]]
        (let [scores (cc/pagerank-scores edges {:backend backend})
              s      (reduce + 0.0 (vals scores))]
          (is (< (Math/abs (- 1.0 s)) 1.0E-6)
              (str "backend " backend " sum=" s)))))))
