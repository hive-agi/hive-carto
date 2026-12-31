;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.artisan.carto.suggest.scorers.centrality-eigenvector-test
  "LSP parity of the :blas-dense eigenvector backend against :clojure, the
   dv-construction probe behind -available?, and the :auto fallback."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-carto.artisan.carto.suggest.scorers.centrality-eigenvector :as eig]))

;; =============================================================================
;; Helpers
;; =============================================================================

(def ^:private eps 1.0E-6)

(defn- max-abs-diff [a b]
  (let [ks (set (concat (keys a) (keys b)))]
    (if (empty? ks)
      0.0
      (apply max (for [k ks]
                   (Math/abs (- (double (get a k 0.0))
                                (double (get b k 0.0)))))))))

(defn- blas-usable? []
  (eig/-available? (eig/get-backend :blas-dense)))

(defn- skip-note []
  (println "SKIP centrality-eigenvector-test: native neanderthal cannot build a dv here; :blas-dense parity not exercised."))

(defn- parity? [edges]
  (< (max-abs-diff (eig/eigenvector-scores edges {:backend :clojure})
                   (eig/eigenvector-scores edges {:backend :blas-dense}))
     eps))

;; Odd cycle + connected => primitive adjacency, so power iteration converges
;; and both backends land on the same Perron vector.
(def ^:private small-graphs
  {:triangle-tail [[:a :b] [:b :c] [:c :a] [:c :d]]
   :two-triangles [[:a :b] [:b :c] [:c :a] [:c :d] [:d :e] [:e :c]]
   :wheel         [[:h :a] [:h :b] [:h :c] [:h :d] [:h :e]
                   [:a :b] [:b :c] [:c :d] [:d :e] [:e :a]]
   :k4            [[:a :b] [:a :c] [:a :d] [:b :c] [:b :d] [:c :d]]})

(def gen-connected-edges
  "Connected graph on k nodes: a triangle 0-1-2, a random spanning tree over
   the rest, plus random extra edges."
  (gen/let [k      (gen/choose 3 25)
            parents (gen/vector (gen/choose 0 1000) (max 0 (- k 3)))
            extras (gen/vector (gen/tuple (gen/choose 0 (dec k))
                                          (gen/choose 0 (dec k)))
                               0 15)]
    (let [node   #(keyword (str "n" %))
          tri    [[0 1] [1 2] [2 0]]
          tree   (map-indexed (fn [i p] [(+ 3 i) (mod p (+ 3 i))]) parents)
          extra  (remove (fn [[a b]] (= a b)) extras)]
      (mapv (fn [[a b]] [(node a) (node b)]) (concat tri tree extra)))))

;; =============================================================================
;; Parity
;; =============================================================================

(deftest blas-dense-parity-small-graphs
  (if-not (blas-usable?)
    (skip-note)
    (doseq [[label edges] small-graphs]
      (testing (name label)
        (is (parity? edges))))))

(deftest blas-dense-on-the-repro-graph-does-not-throw
  (if-not (blas-usable?)
    (skip-note)
    (let [r (eig/eigenvector-scores [[:a :b] [:b :c] [:c :a] [:c :d]]
                                    {:backend :blas-dense})]
      (is (= #{:a :b :c :d} (set (keys r))))
      (is (< (Math/abs (- 1.0 (Math/sqrt (reduce + (map #(* % %) (vals r))))))
             eps)))))

(defspec blas-dense-parity-random-connected 30
  (prop/for-all [edges gen-connected-edges]
    (or (not (blas-usable?)) (parity? edges))))

(deftest auto-on-large-graph-is-served
  (testing ":auto at >= 200 nodes picks a usable backend and matches :clojure"
    (let [ring  (mapv (fn [i] [(keyword (str "v" i))
                               (keyword (str "v" (mod (inc i) 201)))])
                      (range 201))
          auto  (eig/eigenvector-scores ring)
          ref   (eig/eigenvector-scores ring {:backend :clojure})]
      (is (= 201 (count auto)))
      (is (< (max-abs-diff auto ref) eps)))))

;; =============================================================================
;; Probe — fault injection by argument
;; =============================================================================

(deftest dv-constructible-probe
  (testing "a dv that builds and releases reads as usable"
    (let [released (atom nil)]
      (is (true? (eig/dv-constructible? (fn [n] [:vec n])
                                        (fn [v] (reset! released v)))))
      (is (= [:vec 1] @released) "the probe frees what it built")))
  (testing "a throwing dv reads as unusable, never throws"
    (is (false? (eig/dv-constructible?
                 (fn [_] (throw (IllegalArgumentException. "No implementation of method: :raw")))
                 (fn [_] nil)))))
  (testing "a throwing release reads as unusable"
    (is (false? (eig/dv-constructible? (fn [n] n)
                                       (fn [_] (throw (ex-info "release failed" {}))))))))

;; =============================================================================
;; :auto fallback via a stub backend behind the port
;; =============================================================================

(defrecord UnusableBackend []
  eig/IEigenvectorCentralityBackend
  (-name        [_] :blas-dense)
  (-available?  [_] false)
  (-eigenvector [_ _ _] (throw (ex-info "must not run" {}))))

(deftest auto-falls-back-when-blas-unusable
  (let [reg   {:clojure    (eig/get-backend :clojure)
               :blas-dense (->UnusableBackend)}
        large (mapv (fn [i] [i (inc i)]) (range 250))]
    (is (= :clojure (eig/-name (eig/resolve-backend reg :auto large))))
    (is (= :clojure (eig/-name (eig/resolve-backend reg nil large))))
    (testing "an explicit request for the unusable backend is refused with ex-info"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not available"
                            (eig/resolve-backend reg :blas-dense large))))))
