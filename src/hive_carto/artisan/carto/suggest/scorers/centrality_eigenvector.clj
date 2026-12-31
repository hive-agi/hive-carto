;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.scorers.centrality-eigenvector
  "Eigenvector centrality — principal eigenvector of the adjacency matrix.

   x_{k+1} = A · x_k, normalised to unit L2 each step. Converges to the
   eigenvector corresponding to the largest eigenvalue (Perron-Frobenius
   guarantees a real positive one for connected non-negative graphs).

   'PageRank without teleport' — useful when random-walk teleport in
   PageRank biases poorly (e.g. hub-and-spoke topologies).

   Backends (same ISP/DIP/LSP discipline as IPageRankBackend):
   - :clojure     — pure Clojure power iter + L2 normalise. LSP anchor.
   - :blas-dense  — neanderthal mv! + nrm2. Requires neanderthal native."
  (:require [uncomplicate.commons.core :as ucc]
            [hive-dsl.result :refer [rescue]]))

(def ^:const default-max-iter 100)
(def ^:const default-tol      1.0E-9)

;;; ============================================================================
;;; Pure-Clojure reference impl
;;; ============================================================================

(defn- adjacency
  [edges]
  (reduce (fn [adj [a b]]
            (-> adj
                (update a (fnil conj #{}) b)
                (update b (fnil conj #{}) a)))
          {}
          edges))

(defn- all-nodes [edges] (into #{} cat edges))

(defn- l2-norm-map
  ^double [m]
  (Math/sqrt (reduce + 0.0 (map (fn [x] (* (double x) (double x))) (vals m)))))

(defn- normalise-map
  [m]
  (let [n (l2-norm-map m)]
    (if (or (zero? n) (Double/isNaN n))
      m
      (reduce-kv (fn [acc k v] (assoc acc k (/ (double v) n))) {} m))))

(defn eigenvector-clojure
  "Pure-Clojure eigenvector centrality power iteration."
  [edges {:keys [max-iter tol]
          :or   {max-iter default-max-iter
                 tol default-tol}}]
  (let [adj   (adjacency edges)
        nodes (all-nodes edges)
        n     (count nodes)]
    (if (zero? n)
      {}
      (let [seed-val (/ 1.0 (Math/sqrt (double n)))]
        (loop [x    (zipmap nodes (repeat seed-val))
               iter 0]
          (let [x' (normalise-map
                    (into {}
                          (map (fn [v]
                                 [v (reduce + 0.0
                                            (map #(get x % 0.0) (get adj v #{})))])
                               nodes)))
                delta (reduce
                       (fn [m k]
                         (max m (Math/abs (- (double (get x' k 0.0))
                                             (double (get x k 0.0))))))
                       0.0
                       nodes)]
            (if (or (< delta tol) (>= (inc iter) max-iter))
              x'
              (recur x' (inc iter)))))))))

;;; ============================================================================
;;; BLAS-dense impl
;;; ============================================================================

(defn- index-nodes
  [edges]
  (let [nodes (vec (sort-by str (all-nodes edges)))
        idx   (zipmap nodes (range))]
    {:nodes nodes :idx idx :n (count nodes)}))

(defn- build-adjacency-buffer
  ^doubles [edges idx ^long n]
  (let [buf (double-array (* n n))]
    (doseq [[a b] edges]
      (let [ia (long (idx a))
            ib (long (idx b))]
        (aset buf (+ (* ia n) ib) 1.0)
        (when-not (= ia ib)
          (aset buf (+ (* ib n) ia) 1.0))))
    buf))

(defn eigenvector-blas
  "BLAS-backed eigenvector centrality via neanderthal mv! + nrm2."
  [edges {:keys [max-iter tol]
          :or   {max-iter default-max-iter
                 tol default-tol}}]
  (require '[uncomplicate.neanderthal.native])
  (require '[uncomplicate.neanderthal.core])
  (let [nat (find-ns 'uncomplicate.neanderthal.native)
        nc  (find-ns 'uncomplicate.neanderthal.core)
        dge (ns-resolve nat 'dge)
        dv  (ns-resolve nat 'dv)
        mv! (ns-resolve nc 'mv!)
        copy! (ns-resolve nc 'copy!)
        axpy! (ns-resolve nc 'axpy!)
        nrm2 (ns-resolve nc 'nrm2)
        scal! (ns-resolve nc 'scal!)
        entry (ns-resolve nc 'entry)
        transfer! (ns-resolve nc 'transfer!)
        {:keys [nodes idx ^long n]} (index-nodes edges)]
    (if (zero? n)
      {}
      (let [a-buf (build-adjacency-buffer edges idx n)
            seed-val (/ 1.0 (Math/sqrt (double n)))
            seed-buf (double-array n seed-val)]
        (ucc/with-release [A    (dge n n a-buf)
                           x    (dv n)
                           x-next (dv n)
                           diff (dv n)]
          (transfer! seed-buf x)
          (loop [iter 0]
            (when (< iter max-iter)
              ;; x-next ← A · x
              (mv! 1.0 A x 0.0 x-next)
              ;; normalise x-next to unit L2
              (let [nrm (double (nrm2 x-next))]
                (when (pos? nrm)
                  (scal! (/ 1.0 nrm) x-next)))
              ;; diff ← x-next - x
              (copy! x-next diff)
              (axpy! -1.0 x diff)
              (let [delta (double (nrm2 diff))]
                (copy! x-next x)
                (when (>= delta tol)
                  (recur (inc iter))))))
          (persistent!
            (loop [i 0 m (transient {})]
              (if (< i n)
                (recur (inc i) (assoc! m (nodes i) (double (entry x i))))
                m))))))))

(defn dv-constructible?
  "True when `dv-fn` builds a 1-element vector that `release-fn` frees.
   Pure over its two arguments; any throw (missing native lib, a dv that
   rejects its input) reads as false."
  [dv-fn release-fn]
  (rescue false
    (release-fn (dv-fn 1))
    true))

(defn- resolve-native-dv
  "The neanderthal native `dv`, resolved through the same path
   eigenvector-blas uses, so the probe exercises what the backend runs."
  []
  (require '[uncomplicate.neanderthal.native])
  (ns-resolve (find-ns 'uncomplicate.neanderthal.native) 'dv))

(def ^:private blas-dense-usable
  (delay (rescue false
           (dv-constructible? (resolve-native-dv) ucc/release))))

;;; ============================================================================
;;; Protocol — ISP
;;; ============================================================================

(defprotocol IEigenvectorCentralityBackend
  "Pluggable eigenvector centrality engine. LSP contract: ε ≤ tol parity."
  (-name        [this])
  (-available?  [this])
  (-eigenvector [this edges opts]))

(defrecord EigClojureBackend []
  IEigenvectorCentralityBackend
  (-name        [_] :clojure)
  (-available?  [_] true)
  (-eigenvector [_ edges opts] (eigenvector-clojure edges opts)))

(defrecord EigBlasDenseBackend []
  IEigenvectorCentralityBackend
  (-name        [_] :blas-dense)
  (-available?  [_] @blas-dense-usable)
  (-eigenvector [_ edges opts] (eigenvector-blas edges opts)))

(def ^:private registry
  {:clojure    (->EigClojureBackend)
   :blas-dense (->EigBlasDenseBackend)})

(defn list-backends
  []
  (into {} (for [[k b] registry] [k (-available? b)])))

(defn get-backend
  [k]
  (get registry k))

(defn- node-count
  [edges]
  (count (all-nodes edges)))

(defn resolve-backend
  "Pick the backend for `requested` from `reg` (default: the built-in
   registry). :auto/nil prefers :blas-dense at >= 200 nodes only when its
   probe says it is usable, else :clojure."
  ([requested edges] (resolve-backend registry requested edges))
  ([reg requested edges]
   (cond
     (or (nil? requested) (= :auto requested))
     (if (< (node-count edges) 200)
       (get reg :clojure)
       (let [b (get reg :blas-dense)]
         (if (and b (-available? b)) b (get reg :clojure))))

     :else
     (if-let [b (get reg requested)]
       (if (-available? b)
         b
         (throw (ex-info (str "Eigenvector backend " requested " not available")
                         {:requested requested
                          :available (->> reg
                                          (filter (fn [[_ be]] (-available? be)))
                                          (map key)
                                          set)})))
       (throw (ex-info (str "Unknown eigenvector backend: " requested)
                       {:requested requested :registered (set (keys reg))}))))))

(defn eigenvector-scores
  ([edges] (eigenvector-scores edges {}))
  ([edges {:keys [backend] :as opts}]
   (-> (resolve-backend backend edges)
       (-eigenvector edges (dissoc opts :backend)))))
