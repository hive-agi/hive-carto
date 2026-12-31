;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.impact-rows
  "Pure projection of impact levels for an agent: each dependent qn under
   the kind of edge that reaches it, plus a one-line coverage summary."
  (:require [clojure.string :as str]))

(defn edge-via
  "The kind of edge `row` holds: `:call` (static analysis; also a row with no
   `:source-type`), `:macro` (seen in a macroexpansion), `:resolve` (the
   symbol is only quoted, e.g. `(requiring-resolve 'ns/f)`: late-bound,
   never called), `:edn` (config reference), else the source-type as a
   keyword. Pure."
  [{:keys [source-type]}]
  (let [st (some-> source-type name)]
    (cond
      (or (nil? st) (= "automated" st) (str/ends-with? st "-static")) :call
      (= "macroexpanded" st)       :macro
      (= "quoted-symbol" st)       :resolve
      (str/starts-with? st "edn-") :edn
      :else                        (keyword st))))

(def ^:private via-rank
  "Strength of edge kinds, strongest lowest; unlisted kinds rank 5."
  {:call 0 :macro 1 :runtime 2 :resolve 9})

(defn- rank [via] (get via-rank via 5))

(defn stronger-edge
  "Of rows `a` and `b` for one qn, the one whose edge kind is stronger (`a`
   on a tie). Pure."
  [a b]
  (if (< (rank (edge-via b)) (rank (edge-via a))) b a))

(defn by-via
  "Level `rows` as `{via [qn ...]}`: each qn once, under the strongest kind
   among its rows (a qn both called and quoted is a `:call`), qns sorted,
   absent kinds omitted. Require sites (qn `<ns>/ns`) and UUID-only missing
   entries are not dependents and are left out. Pure."
  [rows]
  (->> rows
       (filter :qn)
       (remove (fn [{:keys [qn missing-entry?]}]
                 (or (str/ends-with? (str qn) "/ns")
                     (and missing-entry? (string? qn) (parse-uuid qn)))))
       (reduce (fn [acc row] (update acc (:qn row) #(if % (stronger-edge % row) row))) {})
       (reduce-kv (fn [acc qn row] (update acc (edge-via row) (fnil conj []) qn)) {})
       (reduce-kv (fn [acc via qns] (assoc acc via (vec (sort qns)))) {})))

(defn- qn-ns [qn]
  (let [s (str qn) i (str/index-of s "/")]
    (when (and i (pos? i)) (subs s 0 i))))

(defn by-hop
  "Impact `levels` beyond the first as `{hop {via [qn ...]}}`: level index i
   is hop i+1, so the direct level (hop 1) is left to the caller and every
   later dependent is filed under the exact number of edges that reach it.
   Hops with no dependent are omitted. Pure."
  [levels]
  (into (sorted-map)
        (keep-indexed (fn [i rows]
                        (let [m (by-via rows)]
                          (when (seq m) [(+ i 2) m]))))
        (rest levels)))

(defn summary
  "One line stating an impact answer's coverage from its `direct` by-via map,
   its `hops` map (`by-hop`) and `depth`: counts per hop, namespaces, edge
   kinds and the edge basis. Pure."
  [direct hops depth]
  (let [qns   (fn [m] (mapcat val m))
        all   (concat (qns direct) (mapcat (comp qns val) hops))
        sizes (fn [m] (into {} (map (fn [[k v]] [k (count v)])) m))
        kinds (apply merge-with + (sizes direct) (map (comp sizes val) hops))]
    (str (count all) " dependents in " (count (distinct (keep qn-ns all)))
         " ns (" (count (qns direct)) " direct"
         (apply str (for [[hop m] (sort-by key hops)]
                      (str ", " (count (qns m)) " at hop " hop)))
         ", depth " depth ")"
         (when (seq kinds)
           (str "; " (str/join ", " (for [[k n] (sort-by (fn [[k]] [(rank k) (name k)]) kinds)]
                                      (str n " " (name k))))))
         (when (contains? kinds :resolve) " (quoted, never called)")
         "; analysed edges, aliases resolved, no docstring/comment hits")))
