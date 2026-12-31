;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.cache-partial-trifecta-test
  "Trifecta for `snapshot-incomplete?` — the pure predicate behind the
   CARTO-CORRECTNESS fix. It decides whether a detector run was budget-
   TRUNCATED (so its `[]` is a FALSE 'no findings' that must be flagged
   :partial and never cached) vs genuinely complete. Locks: timestamp
   gating, the incomplete-tag set, and exclusion of informational
   :carto/no-carto / :carto/write-conflict."
  (:require [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.detectors.cache :as cache]))

(def incomplete-tags    #{:carto/budget-exhausted :carto/query-failed :carto/enrich-truncated})
(def informational-tags #{:carto/no-carto :carto/write-conflict})
(def all-tags           (vec (into incomplete-tags informational-tags)))

(defn- entry [tag at] {:result {:error tag} :at at})

(def gen-snapshot-entry
  (gen/let [stage gen/keyword
            tag   (gen/elements all-tags)
            at    (gen/choose 0 1000)]
    [stage (entry tag at)]))

(def gen-args
  (gen/let [entries (gen/vector gen-snapshot-entry 0 8)
            start   (gen/choose 0 1000)]
    [(into {} entries) start]))

;; =============================================================================
;; Trifecta — golden + property + mutation
;; =============================================================================

(deftrifecta snapshot-incomplete?
  hive-carto.cartography.detectors.cache/snapshot-incomplete?
  {:golden-path "test/golden/carto/snapshot-incomplete.edn"
   :apply?      true
   :cases
   {:budget-recent   [{:s (entry :carto/budget-exhausted 100)} 50]
    :query-failed    [{:s (entry :carto/query-failed 100)} 50]
    :enrich-trunc    [{:s (entry :carto/enrich-truncated 100)} 50]
    :too-old         [{:s (entry :carto/budget-exhausted 10)} 50]
    :no-carto        [{:s (entry :carto/no-carto 100)} 50]
    :empty           [{} 50]
    :mixed-fail-wins [{:a (entry :carto/no-carto 100)
                       :b (entry :carto/budget-exhausted 100)} 50]}
   :gen       gen-args
   :pred      boolean?
   :num-tests 200
   :mutations
   [["ignore-timestamp"
     (fn [snapshot _start]
       (boolean (some (fn [[_ {:keys [result]}]]
                        (contains? incomplete-tags (:error result))) snapshot)))]
    ["include-informational"
     (fn [snapshot start]
       (boolean (some (fn [[_ {:keys [result at]}]]
                        (and (>= at start) (some? (:error result)))) snapshot)))]
    ["always-false"
     (fn [_ _] false)]]})

;; =============================================================================
;; Invariants
;; =============================================================================

(defspec informational-only-is-never-partial 200
  (prop/for-all [entries (gen/vector
                           (gen/let [stage gen/keyword
                                     tag   (gen/elements (vec informational-tags))
                                     at    (gen/choose 0 1000)]
                             [stage (entry tag at)])
                           0 8)
                 start (gen/choose 0 1000)]
    (false? (cache/snapshot-incomplete? (into {} entries) start))))

(defspec recent-failure-is-always-detected 200
  (prop/for-all [base  (gen/vector gen-snapshot-entry 0 8)
                 start (gen/choose 0 1000)
                 tag   (gen/elements (vec incomplete-tags))
                 extra (gen/choose 0 500)]
    ;; a fresh truncation at-or-after `start` forces a true verdict
    (true? (cache/snapshot-incomplete?
             (assoc (into {} base) :__inject__ (entry tag (+ start extra)))
             start))))

(defspec monotone-in-start-threshold 200
  ;; raising the threshold can only drop entries as too-old → never flips
  ;; a false verdict to true
  (prop/for-all [snap-entries (gen/vector gen-snapshot-entry 0 8)
                 s0           (gen/choose 0 1000)
                 delta        (gen/choose 0 500)]
    (let [snap (into {} snap-entries)]
      (or (not (cache/snapshot-incomplete? snap (+ s0 delta)))
          (cache/snapshot-incomplete? snap s0)))))
