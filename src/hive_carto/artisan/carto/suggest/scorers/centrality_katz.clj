;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.scorers.centrality-katz
  "Katz centrality — backend registry mirroring IPageRankBackend.

   Katz(v) = Σ_{k=1..∞} α^k · A^k · 1
           ≈ (I − αA)^{-1} · 1 − 1  (for ||αA|| < 1)

   Iterative form (used here): x_{k+1} = 1 + α·A·x_k, with α < 1/λ_max(A)
   to converge. Default α=0.005 — conservative for typical KG densities.

   Backends:
   - :clojure     — pure Clojure power iteration. Always available.
                    Reference impl + LSP anchor (ε ≤ 1e-9).
   - :blas-dense  — neanderthal BLAS-2 (mv!) on dense adjacency. Requires
                    uncomplicate.neanderthal.native. Loses to pure Clojure
                    on sparse graphs.

   Future: :cuda backend (Phase 4 GAV2-4.2)."
  (:require [uncomplicate.commons.core :as ucc]
            [hive-dsl.result :refer [rescue]]))

(def ^:const default-alpha    0.005)
(def ^:const default-max-iter 100)
(def ^:const default-tol      1.0E-9)

;;; ============================================================================
;;; Pure-Clojure reference impl — LSP anchor
;;; ============================================================================

(defn- adjacency
  "Undirected adjacency: {node #{neighbors}}."
  [edges]
  (reduce (fn [adj [a b]]
            (-> adj
                (update a (fnil conj #{}) b)
                (update b (fnil conj #{}) a)))
          {}
          edges))

(defn- all-nodes [edges] (into #{} cat edges))

(defn katz-clojure
  "Pure-Clojure Katz power iteration. Returns {node → score}.

   Opts: {:alpha 0.005 :max-iter 100 :tol 1e-9}"
  [edges {:keys [alpha max-iter tol]
          :or   {alpha default-alpha
                 max-iter default-max-iter
                 tol default-tol}}]
  (let [adj   (adjacency edges)
        nodes (all-nodes edges)
        n     (count nodes)]
    (if (zero? n)
      {}
      (loop [x    (zipmap nodes (repeat 0.0))
             iter 0]
        (let [x' (into {}
                       (map (fn [v]
                              [v (+ 1.0
                                    (* alpha
                                       (reduce + 0.0
                                               (map #(get x % 0.0) (get adj v #{})))))])
                            nodes))
              delta (reduce + 0.0
                            (map (fn [v] (Math/abs (- (double (x' v))
                                                      (double (x v)))))
                                 nodes))]
          (if (or (< delta tol) (>= (inc iter) max-iter))
            x'
            (recur x' (inc iter))))))))

;;; ============================================================================
;;; BLAS-dense impl — neanderthal mv! on dense adjacency
;;; ============================================================================

(defn- index-nodes
  [edges]
  (let [nodes (vec (sort-by str (all-nodes edges)))
        idx   (zipmap nodes (range))]
    {:nodes nodes :idx idx :n (count nodes)}))

(defn- build-adjacency-buffer
  "Dense double[n*n] in column-major order: A[v,u] = A[u,v] = 1 for edge {u,v}."
  ^doubles [edges idx ^long n]
  (let [buf (double-array (* n n))]
    (doseq [[a b] edges]
      (let [ia (long (idx a))
            ib (long (idx b))]
        (aset buf (+ (* ia n) ib) 1.0)
        (when-not (= ia ib)
          (aset buf (+ (* ib n) ia) 1.0))))
    buf))

(defn katz-blas
  "BLAS-backed Katz centrality via neanderthal mv!.

   Requires uncomplicate.neanderthal.native on classpath (auto-resolves
   :openblas backend). Returns {node → score}."
  [edges {:keys [alpha max-iter tol]
          :or   {alpha default-alpha
                 max-iter default-max-iter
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
        asum (ns-resolve nc 'asum)
        entry (ns-resolve nc 'entry)
        {:keys [nodes idx ^long n]} (index-nodes edges)]
    (if (zero? n)
      {}
      (let [a-buf (build-adjacency-buffer edges idx n)
            ones-buf (double-array n 1.0)]
        (ucc/with-release [A    (dge n n a-buf)
                           x    (dv n)
                           x-next (dv n)
                           ones (dv ones-buf)
                           diff (dv n)]
          (loop [iter 0]
            (when (< iter max-iter)
              ;; x-next ← ones (1 vector)
              (copy! ones x-next)
              ;; x-next ← α · A · x + x-next
              (mv! (double alpha) A x 1.0 x-next)
              ;; diff ← x-next; diff ← diff - x
              (copy! x-next diff)
              (axpy! -1.0 x diff)
              (let [delta (asum diff)]
                (copy! x-next x)
                (when (>= delta tol)
                  (recur (inc iter))))))
          (persistent!
            (loop [i 0 m (transient {})]
              (if (< i n)
                (recur (inc i) (assoc! m (nodes i) (double (entry x i))))
                m))))))))

;;; ============================================================================
;;; Protocol — ISP
;;; ============================================================================

(defprotocol IKatzCentralityBackend
  "Pluggable Katz centrality engine. LSP contract: same input → output
   match within tol regardless of backend."
  (-name       [this]              "Stable keyword identifier.")
  (-available? [this]              "True iff runnable; MUST NOT throw.")
  (-katz       [this edges opts]   "Returns {node → score}. Opts as above."))

;;; ============================================================================
;;; Concrete backends
;;; ============================================================================

(defrecord KatzClojureBackend []
  IKatzCentralityBackend
  (-name       [_] :clojure)
  (-available? [_] true)
  (-katz       [_ edges opts] (katz-clojure edges opts)))

(defrecord KatzBlasDenseBackend []
  IKatzCentralityBackend
  (-name       [_] :blas-dense)
  (-available? [_]
    (rescue false
      (require 'uncomplicate.neanderthal.native)
      true))
  (-katz       [_ edges opts] (katz-blas edges opts)))

;;; ============================================================================
;;; Registry + resolver — DIP
;;; ============================================================================

(def ^:private registry
  {:clojure    (->KatzClojureBackend)
   :blas-dense (->KatzBlasDenseBackend)})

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
  "Pick a backend. Explicit kw or :auto for heuristic (n < 200 → :clojure)."
  [requested edges]
  (cond
    (or (nil? requested) (= :auto requested))
    (if (< (node-count edges) 200)
      (get-backend :clojure)
      (let [b (get-backend :blas-dense)]
        (if (-available? b) b (get-backend :clojure))))

    :else
    (if-let [b (get-backend requested)]
      (if (-available? b)
        b
        (throw (ex-info (str "Katz backend " requested " not available")
                        {:requested requested
                         :available (->> (list-backends) (filter val) (map key) set)})))
      (throw (ex-info (str "Unknown Katz backend: " requested)
                      {:requested requested :registered (set (keys registry))})))))

(defn katz-scores
  "Top-level entrypoint. Dispatches via resolve-backend.

   `edges` = seq of [a b] pairs (undirected).
   `opts`  = {:alpha :max-iter :tol :backend}."
  ([edges] (katz-scores edges {}))
  ([edges {:keys [backend] :as opts}]
   (-> (resolve-backend backend edges)
       (-katz edges (dissoc opts :backend)))))
