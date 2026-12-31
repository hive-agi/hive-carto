;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.multi-search-trifecta-test
  "Trifecta (golden + property + mutation) for the pure merge-and-rank core of
   multi-scope carto search — the seam every query model funnels into.

   Model
   -----
   merge-and-rank :: {:hits [MultiHit] :weights {..}? :limit int?} -> [MultiHit]
     1. merge-hits  — dedupe by hit-key ([scope qn] | [scope file line]),
                      union :sources, keep max :embedding-score.
     2. score-hit   — weighted composite (embedding + tag + structural + KG +
                      multi-source bonus).
     3. rank        — sort by score DESC (deterministic tiebreak), cap at limit.

   Facets
   ------
   - Golden  : stable projection [{:scope :qn :sources :score×1e4}] over four
               canonical scenarios (reorder / multi-source merge / cap / empty).
   - Property: generated hit-lists → output is always merge-reduced, ranked
               non-increasing, capped, and every row carries a numeric score.
   - Mutation: broken cores (no-op / unmerged-unranked / scored-but-unsorted)
               must each break ≥1 golden case."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :as tc]
            [hive-carto.cartography.multi-search :as ms]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Fixture builders
;; =============================================================================

(defn- tag-hit [scope qn]
  (ms/tag-row->hit scope {:qn qn :file (str qn ".clj") :line 1 :type "defn"}))

(defn- sem-hit [scope qn score]
  (ms/semantic-hit->hit scope {:qn qn :ns (ms/ns-of qn) :name (ms/name-of qn)
                               :score score}))

;; =============================================================================
;; Stable projection (golden + mutation subject xf)
;; =============================================================================

(defn project-result
  "Order-preserving, float-stable projection of ranked output. Scores are
   integer-scaled (×1e4) so golden EDN does not depend on float printing."
  [rows]
  (mapv (fn [h]
          {:scope   (:scope h)
           :qn      (:qn h)
           :file    (:file h)
           :sources (vec (sort (map name (:sources h))))
           :score   (when (number? (:score h)) (Math/round (* 10000.0 (double (:score h)))))})
        rows))

;; =============================================================================
;; Golden cases
;; =============================================================================

(def ^:private cases
  {:reorder      {:hits  [(tag-hit "hk" "n/a")          ;; tag only      → 0.25
                          (sem-hit "hk" "n/b" 0.95)]    ;; emb 0.5*0.95  → 0.475
                  :limit 10}
   :multi-source {:hits  [(tag-hit "hk" "n/f")
                          (sem-hit "hk" "n/f" 0.6)      ;; merges w/ n/f → #{tag emb}
                          (tag-hit "ha" "n/g")]
                  :limit 10}
   :cap          {:hits  [(sem-hit "hk" "n/1" 0.9) (sem-hit "hk" "n/2" 0.8)
                          (sem-hit "hk" "n/3" 0.7) (sem-hit "hk" "n/4" 0.6)]
                  :limit 2}
   :empty        {:hits [] :limit 5}})

;; =============================================================================
;; Regression — pin the contract directly (in addition to the golden snapshot)
;; =============================================================================

(deftest reorder-case-ranks-by-score
  (let [out (ms/merge-and-rank (:reorder cases))]
    (is (= ["n/b" "n/a"] (map :qn out)) "embedding hit outranks tag-only hit")))

(deftest multi-source-case-merges
  (let [out (ms/merge-and-rank (:multi-source cases))]
    (is (= 2 (count out)) "n/f tag+embedding collapse to one row; n/g separate")
    (let [nf (first (filter #(= "n/f" (:qn %)) out))]
      (is (= #{:tag :embedding} (:sources nf)))
      (is (= "n/f.clj" (:file nf)) "file from tag row survives merge"))))

(deftest cap-case-respects-limit
  (is (= 2 (count (ms/merge-and-rank (:cap cases))))))

(deftest empty-case-is-empty-vec
  (is (= [] (ms/merge-and-rank (:empty cases)))))

;; =============================================================================
;; Property generators
;; =============================================================================

(def ^:private gen-source (gen/elements [:tag :embedding :structural]))

(def ^:private gen-hit
  (gen/let [scope (gen/elements ["a" "b" "c"])
            qn    (gen/elements ["n/f" "n/g" "n/h" nil])
            srcs  (gen/not-empty (gen/set gen-source {:max-elements 3}))
            emb   (gen/one-of [(gen/return nil)
                               (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false})])
            file  (gen/elements ["x.clj" "y.clj"])
            line  (gen/choose 1 50)]
    {:scope scope :qn qn :ns nil :name nil :file file :line line
     :form-type nil :visibility nil :sources srcs :embedding-score emb
     :preview nil :match-str nil :bindings nil}))

(def ^:private gen-input
  (gen/let [hits  (gen/vector gen-hit 0 12)
            limit (gen/choose 1 20)]
    {:hits hits :limit limit}))

;; =============================================================================
;; Property predicate (output-intrinsic invariants)
;; =============================================================================

(defn ranked-output-valid?
  "Output invariants checkable from the result alone: it is a vector, every
   row carries a numeric score + non-empty sources, and scores are
   non-increasing (ranked DESC)."
  [rows]
  (and (vector? rows)
       (every? #(and (number? (:score %)) (seq (:sources %))) rows)
       (or (< (count rows) 2) (apply >= (map :score rows)))))

;; =============================================================================
;; Input-aware property specs (need both input + output)
;; =============================================================================

(tc/defspec prop-merge-and-rank-bounded 100
  (prop/for-all [input gen-input]
    (let [out (ms/merge-and-rank input)]
      (and (<= (count out) (count (:hits input)))   ;; merge never grows the set
           (<= (count out) (:limit input))          ;; cap honoured
           (ranked-output-valid? out)))))

(tc/defspec prop-result-keys-unique 100
  (prop/for-all [input gen-input]
    (let [out  (ms/merge-and-rank input)
          keys (map ms/hit-key out)]
      (= (count keys) (count (distinct keys))))))

;; =============================================================================
;; Trifecta — golden + property + mutation in one spec
;; =============================================================================

(deftrifecta merge-and-rank-contract
  hive-carto.cartography.multi-search/merge-and-rank
  {:golden-path "test/golden/cartography/multi-search.edn"
   :cases       cases
   :xf          project-result
   :gen         gen-input
   :pred        ranked-output-valid?
   :num-tests   100
   :mutations   [["returns-empty"      (fn [_] [])]
                 ["unmerged-unranked"  (fn [{:keys [hits]}] (vec hits))]
                 ["scored-but-unsorted"
                  (fn [{:keys [hits weights]}]
                    (mapv #(assoc % :score (ms/score-hit % weights))
                          (ms/merge-hits (or hits []))))]]})
