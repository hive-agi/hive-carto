;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.scorers.centrality-blas
  "BLAS-backed PageRank — column-stochastic dense transition matrix
   driven by neanderthal `mv!` (BLAS-2 dgemv) and BLAS-1 ops.

   Stratification (CPPB):
     C — `index-graph`    : node↔int bijection + degree[] from edge seq
     P — `build-T-matrix` : promote edges into a dense col-stochastic dge
     P — `power-iter!`    : pipeline of mv! / axpy! / asum! per step
     B — `pagerank-scores-blas` : boundary; returns {node → score}

   Algorithm: r_{k+1} = (1-d)/n · 1 + d · T · r_k where T[v,u] = 1/deg(u)
   for each undirected edge {u,v}. Power iteration to L1 convergence.

   Backend: requires :openblas neanderthal native, loaded lazily when the
   dense BLAS backend is called. Caller decides backend via `pagerank-scores`
   :backend opt — see `centrality.clj`."
  (:require [uncomplicate.neanderthal.core :as nc]
            [uncomplicate.commons.core :as ucc]))

;;; ============================================================================
;;; C — Collect: node bijection + degrees
;;; ============================================================================

(defn- canonical-edges
  "Dedupe an edge seq into a canonical set of unordered pairs. Matches the
   set-based adjacency used by `centrality-backends/pagerank-clojure` so
   every backend honours the LSP contract on multi-graphs / repeated
   edges."
  [edges]
  (let [seen (java.util.HashSet.)
        out  (java.util.ArrayList.)]
    (doseq [[a b] edges]
      (let [pair (if (and (instance? Comparable a)
                          (instance? Comparable b)
                          (= (class a) (class b))
                          (neg? (compare a b)))
                   [a b]
                   [b a])
            ;; Pair as set-like key: same key for [a b] and [b a].
            k    (hash-set a b)]
        (when-not (.contains seen k)
          (.add seen k)
          (.add out pair))))
    (vec out)))

(defn- index-graph
  "Single pass over edges → {:nodes vec, :idx {node→int}, :deg long-array, :n long}.
   Self-loops contribute deg=1 (matching the set-based adjacency in
   `centrality-backends/pagerank-clojure`). Edges are deduped via
   `canonical-edges` first."
  [edges]
  (let [edges' (canonical-edges edges)
        nodes (java.util.ArrayList.)
        idx   (java.util.HashMap.)
        deg   (java.util.HashMap.)]
    (doseq [[a b] edges']
      (when-not (.containsKey idx a)
        (.put idx a (.size idx))
        (.add nodes a)
        (.put deg a 0))
      (when-not (.containsKey idx b)
        (.put idx b (.size idx))
        (.add nodes b)
        (.put deg b 0))
      (.put deg a (inc (long (.get deg a))))
      (when-not (= a b)
        (.put deg b (inc (long (.get deg b))))))
    (let [n (.size nodes)
          deg-arr (long-array n)]
      (dotimes [i n]
        (aset deg-arr i (long (.get deg (.get nodes i)))))
      {:nodes (vec nodes)
       :idx (into {} idx)
       :deg deg-arr
       :n n
       :edges edges'})))

;;; ============================================================================
;;; P — Promote: dense col-stochastic transition matrix
;;; ============================================================================

(defn- build-T-buffer
  "Build double[] of size n*n in column-major order. T[v,u] = 1/deg(u)
   if edge {u,v} exists. Undirected → both (a,b) and (b,a) get set per
   edge; self-loops set the single (a,a) cell once. Caller transfers
   into a `dge`."
  ^doubles [edges idx ^longs deg ^long n]
  (let [buf (double-array (* n n))]
    (doseq [[a b] edges]
      (let [ia (long (idx a))
            ib (long (idx b))
            da (aget deg ia)
            db (aget deg ib)
            inv-da (if (pos? da) (/ 1.0 da) 0.0)
            inv-db (if (pos? db) (/ 1.0 db) 0.0)]
        ;; col-major: index = col*n + row. T[ib,ia] (row ib, col ia):
        (aset buf (+ (* ia n) ib) (+ (aget buf (+ (* ia n) ib)) inv-da))
        (when-not (= ia ib)
          (aset buf (+ (* ib n) ia) (+ (aget buf (+ (* ib n) ia)) inv-db)))))
    buf))

;;; ============================================================================
;;; P — Pipeline: power iteration via neanderthal mv! / axpy! / asum
;;; ============================================================================

(defn- power-iter!
  "Mutates `r-cur` toward fixed point. Returns final iter count.

   Per step:
     r-next ← base                  (copy!)
     r-next ← d·T·r-cur + r-next     (mv!)
     diff   ← r-next                 (copy!)
     diff   ← diff − r-cur           (axpy! -1)
     delta  ← Σ |diff|               (asum)
     swap r-cur r-next via copy

   Converges when delta < tol or iters reached."
  [T r-cur r-next base diff damping iters tol]
  (let [d   (double damping)
        n-i (long iters)
        t   (double tol)]
    (loop [i 0]
      (if (>= i n-i)
        i
        (do
          (nc/copy! base r-next)
          (nc/mv! d T r-cur 1.0 r-next)
          (nc/copy! r-next diff)
          (nc/axpy! -1.0 r-cur diff)
          (let [delta (nc/asum diff)]
            (nc/copy! r-next r-cur)
            (if (< delta t)
              (inc i)
              (recur (inc i)))))))))

;;; ============================================================================
;;; B — Boundary: pure-Clojure interface
;;; ============================================================================

(defn pagerank-scores-blas
  "BLAS-backed PageRank over undirected graph implied by `edges`.

   Returns {node → score}; scores sum to ~1.0. Same contract as
   `centrality/pagerank-scores`. Empty edges → {}.

   Opts: {:damping 0.85 :iters 30 :tol 1e-6}"
  ([edges] (pagerank-scores-blas edges {}))
  ([edges {:keys [damping iters tol] :or {damping 0.85 iters 30 tol 1.0E-6}}]
   (let [{:keys [nodes idx deg ^long n edges]} (index-graph edges)]
     (if (zero? n)
       {}
       (let [dge      (requiring-resolve 'uncomplicate.neanderthal.native/dge)
             dv       (requiring-resolve 'uncomplicate.neanderthal.native/dv)
             t-buf    (build-T-buffer edges idx deg n)
             init-val (/ 1.0 n)
             base-val (/ (- 1.0 (double damping)) n)]
         (ucc/with-release [T      (dge n n t-buf)
                            r-cur  (dv (repeat n init-val))
                            r-next (dv n)
                            base   (dv (repeat n base-val))
                            diff   (dv n)]
           (power-iter! T r-cur r-next base diff
                        (double damping) (long iters) (double tol))
           (persistent!
             (loop [i 0 m (transient {})]
               (if (< i n)
                 (recur (inc i) (assoc! m (nodes i) (.entry r-cur i)))
                 m)))))))))

;;; ============================================================================
;;; CSR sparse path — preferred at realistic graph density (avg-deg ≪ n).
;;;
;;; Empirical: dense BLAS-2 dgemv loses to pure-Clojure on n=2500/avg-deg=8
;;; (160ms vs 44ms) because most of the 6.25M cells are zero. CSR matvec is
;;; O(nnz) per iter, tight loop on primitive int[]/double[]. neanderthal
;;; supplies BLAS-1 (axpy/asum) on the rank vector via a `dv` view of the
;;; same backing double[].
;;; ============================================================================

(defn- build-csr
  "Build out-CSR for an undirected edge seq. For each edge {u,v} we record:
     − slot at col u, row v, val 1/deg(u)
     − slot at col v, row u, val 1/deg(v)
   Self-loops contribute a single (col=u, row=u) slot rather than two,
   so the resulting matrix matches the set-based adjacency used by
   `pagerank-clojure`.

   Returns {:col-ptr int[n+1], :row-idx int[nnz], :val double[nnz]}
   where nnz = 2·|non-loop edges| + |self-loops|."
  [edges idx ^longs deg ^long n]
  (let [self-loop?  (fn [[a b]] (= a b))
        non-loops   (count (remove self-loop? edges))
        loops       (count (filter self-loop? edges))
        nnz         (+ (* 2 non-loops) loops)
        col-ptr (int-array (inc n))
        row-idx (int-array nnz)
        val-arr (double-array nnz)]
    ;; First pass: count entries per column. Self-loops contribute 1
    ;; cell at col=ia; non-loops contribute one cell per endpoint.
    (doseq [[a b] edges]
      (let [ia (long (idx a))
            ib (long (idx b))]
        (aset col-ptr (inc ia) (inc (aget col-ptr (inc ia))))
        (when-not (= ia ib)
          (aset col-ptr (inc ib) (inc (aget col-ptr (inc ib)))))))
    ;; Prefix sum → col-ptr.
    (loop [i 1]
      (when (<= i n)
        (aset col-ptr i (+ (aget col-ptr (dec i)) (aget col-ptr i)))
        (recur (inc i))))
    ;; Second pass: fill row-idx + val using a per-col cursor.
    (let [cursor (int-array n)]
      (doseq [[a b] edges]
        (let [ia (long (idx a))
              ib (long (idx b))
              da (aget deg ia)
              db (aget deg ib)
              inv-da (if (pos? da) (/ 1.0 da) 0.0)
              inv-db (if (pos? db) (/ 1.0 db) 0.0)
              pa (+ (aget col-ptr ia) (aget cursor ia))]
          (aset row-idx pa ib)
          (aset val-arr pa inv-da)
          (aset cursor ia (inc (aget cursor ia)))
          (when-not (= ia ib)
            (let [pb (+ (aget col-ptr ib) (aget cursor ib))]
              (aset row-idx pb ia)
              (aset val-arr pb inv-db)
              (aset cursor ib (inc (aget cursor ib))))))))
    {:col-ptr col-ptr :row-idx row-idx :val val-arr}))

(defn- csr-mv!
  "y ← α·T·x + β·y where T is held in CSR (col-major: col-ptr / row-idx / val).

   Iterates over columns, accumulates val[k]·x[col] into y[row[k]]. Pure
   primitive loop — no boxing, no allocations."
  [alpha ^ints col-ptr ^ints row-idx ^doubles val-arr
   ^doubles x beta ^doubles y n]
  (let [a (double alpha)
        b (double beta)
        m (long n)]
    (if (zero? b)
      (java.util.Arrays/fill y 0.0)
      (when-not (== b 1.0)
        (dotimes [i m]
          (aset y i (* b (aget y i))))))
    (loop [c 0]
      (when (< c m)
        (let [start (aget col-ptr c)
              stop  (aget col-ptr (inc c))
              xc    (* a (aget x c))]
          (loop [k start]
            (when (< k stop)
              (let [r (aget row-idx k)]
                (aset y r (+ (aget y r) (* (aget val-arr k) xc))))
              (recur (inc k))))
          (recur (inc c)))))))

(defn- l1-delta
  "Σ |a[i] − b[i]|. Primitive loop."
  ^double [^doubles a ^doubles b ^long n]
  (loop [i 0 acc 0.0]
    (if (< i n)
      (recur (inc i) (+ acc (Math/abs (- (aget a i) (aget b i)))))
      acc)))

(defn pagerank-scores-csr
  "Sparse-CSR PageRank — preferred backend on realistic call graphs.

   Same contract as `centrality/pagerank-scores`. Empty edges → {}.
   Opts: {:damping 0.85 :iters 30 :tol 1e-6}.

   Performance: O(nnz) per power-iter step on primitive arrays."
  ([edges] (pagerank-scores-csr edges {}))
  ([edges {:keys [damping iters tol] :or {damping 0.85 iters 30 tol 1.0E-6}}]
   (let [{:keys [nodes idx deg ^long n edges]} (index-graph edges)]
     (if (zero? n)
       {}
       (let [{:keys [^ints col-ptr ^ints row-idx ^doubles val]}
             (build-csr edges idx deg n)
             d        (double damping)
             tolerance (double tol)
             n-iters  (long iters)
             init-val (/ 1.0 n)
             base-val (/ (- 1.0 d) n)
             r-cur    (double-array n init-val)
             r-next   (double-array n)]
         (loop [i 0]
           (if (>= i n-iters)
             nil
             (do
               ;; r-next ← base
               (java.util.Arrays/fill r-next base-val)
               ;; r-next ← d·T·r-cur + r-next
               (csr-mv! d col-ptr row-idx val r-cur 1.0 r-next n)
               (let [delta (l1-delta r-cur r-next n)]
                 (System/arraycopy r-next 0 r-cur 0 n)
                 (if (< delta tolerance)
                   nil
                   (recur (inc i)))))))
         (persistent!
           (loop [i 0 m (transient {})]
             (if (< i n)
               (recur (inc i) (assoc! m (nodes i) (aget r-cur i)))
               m))))))))
