;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.suggest.rankers.pareto
  "Multi-objective ranker for scored clusters. Registers as `:pareto` with
   `p/make-ranker` and implements `p/IClusterRanker`.

   Candidates arrive shaped
   `{:qns #{...} :metrics {:cohesion _ :coupling _ :size _}}` and are returned
   reordered, never filtered — `:limit` is a soft cap applied after ordering.

   opts:
     :size-band [lo hi]  enable the size objective; omit to drop it.
     :limit     n        cap on the returned seq.

   Tiebreak weights are supplied by the caller, unsealed from the licence
   stamp of an artifact that carries one (`licensed-default-weights`), or
   equal (`equal-weights`)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-carto.artisan.carto.suggest.protocols :as p]
            [hive-license.derive :as derive])
  (:import (java.io PushbackReader)
           (java.util.jar JarFile)))

(def pareto-weights-purpose
  "KDF/AES-GCM domain shared with hive-store's artifact minter."
  "hive-carto/pareto-default-weights/v1")

(def ^:private weight-keys #{:cohesion :coupling-inv :size})

(defn- valid-weights? [weights]
  (and (map? weights)
       (= weight-keys (set (keys weights)))
       (every? number? (vals weights))))

(def equal-weights
  "The default of a build without a licence stamp: no objective is favoured."
  {:cohesion 1/3 :coupling-inv 1/3 :size 1/3})

(def ^:private license-resource-path "META-INF/hive-license.edn")

(defn- read-license-stamp [reader]
  (edn/read (PushbackReader. reader)))

(defn- artifact-license-stamp
  "Read only the license embedded beside this namespace's generated class.
   Avoid classloader-wide resource lookup: another licensed JAR may contain
   the same META-INF path."
  []
  (let [anchor (Class/forName
                "hive_carto.artisan.carto.suggest.rankers.pareto$licensed_default_weights")
        location (some-> anchor
                         .getProtectionDomain
                         .getCodeSource
                         .getLocation
                         .toURI
                         io/file)]
    (cond
      (and location (.isDirectory location))
      (let [resource (io/file location license-resource-path)]
        (when (.isFile resource)
          (with-open [reader (io/reader resource)]
            (read-license-stamp reader))))

      (and location (.isFile location))
      (with-open [jar (JarFile. location)]
        (when-let [entry (.getJarEntry jar license-resource-path)]
          (with-open [reader (io/reader (.getInputStream jar entry))]
            (read-license-stamp reader))))

      :else nil)))

(defn licensed-default-weights
  "Unseal the Pareto kernel constants from a minted artifact license stamp.

   Zero arity reads META-INF/hive-license.edn from the artifact classpath.
   One arity accepts the parsed stamp for tests/injected runtimes. Missing,
   damaged, or differently licensed ciphertext fails closed."
  ([]
   (let [stamp (artifact-license-stamp)]
     (when-not stamp
       (throw (ex-info "licensed Pareto weights are absent"
                       {:license/error :sealed-constant-missing})))
     (licensed-default-weights stamp)))
  ([stamp]
   (let [signed (:license/signed stamp)
         ciphertext (get-in stamp
                            [:license/sealed
                             :hive-carto/pareto-default-weights-v1])
         plaintext (when (and signed (string? ciphertext))
                     (derive/unseal signed pareto-weights-purpose ciphertext))
         weights (when plaintext
                   (try (edn/read-string plaintext)
                        (catch Exception _ nil)))]
     (when-not (valid-weights? weights)
       (throw (ex-info "licensed Pareto weights cannot be recovered"
                       {:license/error :sealed-constant-invalid})))
     weights)))

(defn- size-fit
  "Map raw cluster `size` to a [0,1] adherence score under `[lo hi]` band.
   Returns nil when `band` is absent so callers can drop the objective.
   `mid` is the band center; full score 1.0 at `mid`, degrading linearly to
   0.0 at a distance of `half-range` from `mid`, clamped below by 0."
  [size band]
  (when (and band size)
    (let [[lo hi] band
          mid (/ (+ lo hi) 2.0)
          half (max 1.0 (/ (- hi lo) 2.0))
          dist (Math/abs (double (- size mid)))
          raw (- 1.0 (/ dist half))]
      (max 0.0 (min 1.0 raw)))))

(defn- project
  "Extract the higher-is-better objective vector for `candidate`.
   Returns a map of objective-key → score. `:size` key is only present
   when `size-band` was supplied."
  [candidate size-band]
  (let [{:keys [cohesion coupling size]} (:metrics candidate)
        base {:cohesion (double (or cohesion 0.0))
              :coupling-inv (- 1.0 (double (or coupling 0.0)))}
        fit (size-fit size size-band)]
    (cond-> base
      fit (assoc :size fit))))

(defn- dominates?
  "True iff `a` dominates `b`: `a` is `>=` on every shared objective and
   strictly `>` on at least one. Keys are drawn from `a` — callers MUST
   ensure `a` and `b` were projected with the same `size-band`."
  [a b]
  (let [ks (keys a)
        ge? (every? (fn [k] (>= (double (get a k))
                                (double (get b k))))
                    ks)
        gt? (some (fn [k] (> (double (get a k))
                             (double (get b k))))
                  ks)]
    (and ge? (boolean gt?))))

(defn- weighted-sum
  "Dot-product of `objectives` with `weights`. Missing keys contribute 0,
   which naturally handles the size-band-omitted case."
  [objectives weights]
  (reduce-kv (fn [acc k w]
               (+ acc (* (double w) (double (get objectives k 0.0)))))
             0.0
             weights))

(defn- frontier
  "Return `[frontier-set dominated-set]` as vectors of indices into
   `objectives-vec`. O(n^2) which is fine at our cluster counts (dozens)."
  [objectives-vec]
  (let [n (count objectives-vec)
        idxs (range n)]
    (reduce (fn [[front dom] i]
              (let [oi (nth objectives-vec i)
                    dominated? (some (fn [j]
                                       (when (not= i j)
                                         (dominates? (nth objectives-vec j) oi)))
                                     idxs)]
                (if dominated?
                  [front (conj dom i)]
                  [(conj front i) dom])))
            [[] []]
            idxs)))

(defrecord ParetoRanker [weights]
  p/IClusterRanker
  (rank [_ scored opts]
    (let [scored-vec (vec scored)
          size-band (:size-band opts)
          limit (:limit opts)
          objectives-vec (mapv #(project % size-band) scored-vec)
          weights* weights
          score-of (fn [i] (weighted-sum (nth objectives-vec i) weights*))
          [front-idxs dom-idxs] (frontier objectives-vec)
          sort-by-score (fn [idxs]
                          (sort-by (fn [i] (- (score-of i))) idxs))
          ordered (concat (sort-by-score front-idxs)
                          (sort-by-score dom-idxs))
          picked (map (fn [i] (nth scored-vec i)) ordered)]
      (if (and limit (pos? limit))
        (take limit picked)
        picked))))

(defmethod p/make-ranker :pareto [{:keys [weights license-stamp]}]
  (->ParetoRanker
   (or weights
       (if license-stamp
         (licensed-default-weights license-stamp)
         (if-let [stamp (artifact-license-stamp)]
           (licensed-default-weights stamp)
           equal-weights)))))
