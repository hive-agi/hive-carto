;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.scorers.centrality-backends
  "Backend registry for PageRank — ISP/DIP/LSP for centrality.

   ## ISP
   `IPageRankBackend` is a 3-method port: name, availability, computation.
   Detectors only ever talk to `pagerank-scores` (centrality.clj); they
   never see backend types.

   ## DIP
   `centrality.clj/pagerank-scores` depends on the protocol, never on a
   concrete impl. Backend selection is a runtime choice via
   `resolve-backend` against a registry.

   ## LSP
   Every backend honours the same numeric contract: `-pagerank` returns
   {node → score} that sums to ~1.0 and is ε-close (≤ 1e-9) to every
   other backend on the same input. A backend that violates this is
   broken, not a 'special' impl.

   ## Backends
   - `:clojure`        — pure Clojure (centrality/pagerank-scores). Always
                          available. Reference impl for trifecta.
   - `:csr-primitive`  — CSR + primitive double[] matvec
                          (centrality-blas/pagerank-scores-csr). 5–10×
                          faster on realistic call graphs.
   - `:blas-dense`     — neanderthal dense BLAS-2 dgemv. Loses to CSR on
                          sparse graphs; kept for tiny dense graphs and
                          as a regression cross-check.
   - `:cuda`           — clojurecuda GPU stub. Currently unavailable
                          (cuda-platform excluded from deps; see follow-up
                          kanban). Slot reserved for plug-in when ready.

   ## Auto-resolve heuristic
   When caller doesn't pin a backend:
   - n < 200            → `:clojure` (overhead dominates speedup)
   - 200 ≤ n            → `:csr-primitive`
   - future, n ≥ 50000  → `:cuda` once available."
  (:require [hive-carto.artisan.carto.suggest.scorers.centrality-blas :as cb]
            [hive-dsl.result :refer [rescue]]))

;;; ============================================================================
;;; Pure-Clojure reference impl — duplicated from centrality.clj's original
;;; body to avoid a cycle (centrality requires backends; backends would need
;;; centrality). The reference impl lives here as the LSP anchor; trifecta
;;; tests verify every other backend matches this output.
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

(defn pagerank-clojure
  "Pure-Clojure power iteration over the undirected graph implied by `edges`.
   Reference impl — slow but unambiguous."
  [edges {:keys [damping iters tol] :or {damping 0.85 iters 30 tol 1.0E-6}}]
  (let [adj   (adjacency edges)
        nodes (all-nodes edges)
        n     (count nodes)]
    (if (zero? n)
      {}
      (let [base (/ (- 1.0 damping) n)
            init (zipmap nodes (repeat (/ 1.0 n)))]
        (loop [r init, i 0]
          (if (>= i iters)
            r
            (let [r' (into {}
                           (map (fn [v]
                                  (let [in-sum (reduce
                                                (fn [s u]
                                                  (let [du (count (adj u))]
                                                    (if (pos? du)
                                                      (+ s (/ (double (r u)) du))
                                                      s)))
                                                0.0
                                                (adj v))]
                                    [v (+ base (* damping in-sum))])))
                           nodes)
                  delta (reduce + 0.0
                                (map (fn [v] (Math/abs (- (double (r' v))
                                                          (double (r v)))))
                                     nodes))]
              (if (< delta tol)
                r'
                (recur r' (inc i))))))))))

;;; ============================================================================
;;; Protocol — ISP
;;; ============================================================================

(defprotocol IPageRankBackend
  "Pluggable PageRank engine. Honour the LSP contract: same input → same
   output (ε ≤ 1e-9) regardless of backend. Implementations live in
   private records inside this ns; consumers go through `resolve-backend`."
  (-name        [this]
    "Stable keyword identifier (e.g. :csr-primitive). Used in opts +
     telemetry tags.")
  (-available?  [this]
    "Returns true when the backend can run in the current JVM (native libs
     present, GPU device reachable, …). False backends MUST NOT throw on
     `-available?`; the resolver inspects this before dispatch.")
  (-pagerank    [this edges opts]
    "Compute PageRank over the undirected graph implied by `edges`.
     Returns {node → score}. Opts: {:damping 0.85 :iters 30 :tol 1e-6}.

     Backends MAY accept additional opts (e.g. `:device-id` for CUDA);
     unknown opts are ignored."))

;;; ============================================================================
;;; Concrete backends — LSP-equivalent over the numeric contract
;;; ============================================================================

(defrecord ClojureBackend []
  IPageRankBackend
  (-name        [_] :clojure)
  (-available?  [_] true)
  (-pagerank    [_ edges opts] (pagerank-clojure edges opts)))

(defrecord CsrPrimitiveBackend []
  IPageRankBackend
  (-name        [_] :csr-primitive)
  (-available?  [_] true)
  (-pagerank    [_ edges opts] (cb/pagerank-scores-csr edges opts)))

(defrecord BlasDenseBackend []
  IPageRankBackend
  (-name        [_] :blas-dense)
  (-available?  [_]
    (rescue false
      (require 'uncomplicate.neanderthal.native)
      true))
  (-pagerank    [_ edges opts] (cb/pagerank-scores-blas edges opts)))

(defrecord CudaBackend []
  IPageRankBackend
  (-name        [_] :cuda)
  (-available?  [_]
    (rescue false
      (require 'uncomplicate.clojurecuda.core)
      true))
  (-pagerank    [_ _edges _opts]
    (throw (ex-info "CUDA backend not implemented yet — clojurecuda runtime missing"
                    {:reason :not-implemented
                     :follow-up "kanban: re-add org.bytedeco/cuda redist + write CSR matvec kernel"
                     :name :cuda}))))

;;; ============================================================================
;;; Registry + resolver — DIP
;;; ============================================================================

(def ^:private registry
  {:clojure       (->ClojureBackend)
   :csr-primitive (->CsrPrimitiveBackend)
   :blas-dense    (->BlasDenseBackend)
   :cuda          (->CudaBackend)})

(defn list-backends
  "Diagnostic: each backend keyword + availability."
  []
  (into {} (for [[k b] registry] [k (-available? b)])))

(defn get-backend
  "Lookup by keyword. Returns nil when unknown."
  [k]
  (get registry k))

(defn- node-count
  "Cheap upper bound on |V| from the edge seq — used by the auto-resolver."
  [edges]
  (count (into #{} cat edges)))

(defn resolve-backend
  "Pick a backend by request kw, falling back to the auto-heuristic.

   Rules:
   - Explicit `requested` keyword: use it if available; if requested but
     unavailable, throw — silent fallback hides config bugs.
   - `requested` nil: heuristic by `(node-count edges)`:
       n < 200          → :clojure
       n ≥ 200          → :csr-primitive
   - `:auto` keyword: same as nil (explicit request to use heuristic)."
  ([requested edges]
   (cond
     (or (nil? requested) (= :auto requested))
     (let [n (node-count edges)]
       (if (< n 200)
         (get-backend :clojure)
         (get-backend :csr-primitive)))

     :else
     (if-let [b (get-backend requested)]
       (if (-available? b)
         b
         (throw (ex-info (str "PageRank backend " requested " is not available")
                         {:requested requested
                          :available (->> (list-backends) (filter val) (map key) set)})))
       (throw (ex-info (str "Unknown PageRank backend: " requested)
                       {:requested requested
                        :registered (set (keys registry))}))))))
