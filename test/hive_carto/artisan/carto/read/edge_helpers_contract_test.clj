;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.edge-helpers-contract-test
  "Schema-derived facets for `read.edge-helpers`, driven by its own `m/=>`
   contracts (read back through `contract-io`, never a test-local copy).

   `NodeId`, `Relation`, `Confidence` and the coordinate attrs of `KgEdge`
   carry `:gen/elements` pools in the source, so generated edges share
   endpoints and call sites: without that the dedup and self-loop relations
   below would hold vacuously.

   `edge-helpers-trifecta-test` keeps the hand-written select-neighbors
   cases; this namespace adds the contract-driven facets and the
   contract-coverage gate over the whole file."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.carto.read.edge-helpers :as eh]
            [hive-carto.test-support.contract-io :as cio]))

;; =============================================================================
;; Pure edge algebra
;; =============================================================================

;; THEOREM: union-edges is the concatenation, in id order, of each id's edges;
;; an id missing from the map contributes nothing, and no ids answers nil.
(hst/deftrifecta-from-schema union-edges-concatenates-in-id-order
  eh/union-edges
  {:in  (cio/in #'eh/union-edges)
   :out (cio/out #'eh/union-edges)
   :rel (fn [[by-id ids] out]
          (if (seq ids)
            (= out (vec (mapcat #(get by-id % []) ids)))
            (nil? out)))
   :golden-path "test/golden/carto/edge-helpers-union-edges.edn"
   :n-cases 6
   :num-tests 200})

;; THEOREM: dedup-edges keeps a subset of its input, in input order, holding
;; at most one edge per call site of each [from to relation] pair, and never
;; loses a pair.
(hst/deftrifecta-from-schema dedup-edges-keeps-one-edge-per-call-site
  eh/dedup-edges
  {:in  (cio/in #'eh/dedup-edges)
   :out (cio/out #'eh/dedup-edges)
   :rel (fn [[edges] out]
          (let [pair (juxt :kg-edge/from :kg-edge/to :kg-edge/relation)
                site (juxt :kg-edge/from :kg-edge/to :kg-edge/relation
                           :kg-edge/file :kg-edge/line :kg-edge/col)
                located (filter #(some? (:kg-edge/line %)) out)]
            (and (every? (set edges) out)
                 (= (set (map pair edges)) (set (map pair out)))
                 (= (count located) (count (distinct (map site located))))
                 ;; a pair with a located edge keeps no aggregate edge
                 (let [lp (set (map pair located))]
                   (not-any? #(and (nil? (:kg-edge/line %)) (lp (pair %))) out)))))
   :golden-path "test/golden/carto/edge-helpers-dedup-edges.edn"
   :n-cases 6
   :num-tests 300})

;; THEOREM: the surviving refs are exactly the edges of the relation whose
;; neighbor end is outside id-set, projected to [neighbor confidence], in order.
(hst/deftrifecta-from-schema surviving-refs-are-the-filtered-projection
  eh/surviving-neighbor-refs
  {:in  (cio/in #'eh/surviving-neighbor-refs)
   :out (cio/out #'eh/surviving-neighbor-refs)
   :rel (fn [[edges {:keys [relation neighbor-key id-set]}] out]
          (= out (into []
                       (comp (filter #(= relation (:kg-edge/relation %)))
                             (remove #(contains? id-set (get % neighbor-key)))
                             (map (fn [e] [(get e neighbor-key) (:kg-edge/confidence e)])))
                       edges)))
   :num-tests 300})

;; THEOREM: select-neighbors answers one row per surviving deduped ref whose
;; projection returned a row, and its truncation metadata counts the rest.
(hst/deftrifecta-from-schema select-neighbors-counts-what-it-drops
  eh/select-neighbors
  {:in  (cio/in #'eh/select-neighbors)
   :out (cio/out #'eh/select-neighbors)
   :rel (fn [[edges opts] out]
          (let [refs (eh/surviving-neighbor-refs (eh/dedup-edges edges) opts)
                kept (keep (fn [[nid conf]] ((:edge->row-fn opts) nid conf)) refs)
                info (eh/truncation-info out)]
            (and (= (count out) (count kept))
                 (if (< (count kept) (count refs))
                   (= info {:truncated true :dropped (- (count refs) (count kept))
                            :total (count refs) :authoritative false})
                   (nil? info)))))
   :num-tests 200})

;; =============================================================================
;; Id coercion
;; =============================================================================

;; THEOREM: entry-ids-of prefers the distinct plural ids, falls back to the
;; singular id, and answers [] otherwise.
(hst/deftrifecta-from-schema entry-ids-prefer-the-plural-form
  eh/entry-ids-of
  {:in  (cio/in #'eh/entry-ids-of)
   :out (cio/out #'eh/entry-ids-of)
   :rel (fn [[resolved] out]
          (cond
            (seq (:entry-ids resolved)) (= out (vec (distinct (:entry-ids resolved))))
            (:entry-id resolved)        (= out [(:entry-id resolved)])
            :else                       (= out [])))
   :golden-path "test/golden/carto/edge-helpers-entry-ids-of.edn"
   :n-cases 8
   :num-tests 300})

;; THEOREM: normalize-ids wraps a scalar, vectorizes a collection, and maps nil
;; to [].
(hst/deftrifecta-from-schema normalize-ids-vectorizes
  eh/normalize-ids
  {:in  (cio/in #'eh/normalize-ids)
   :out (cio/out #'eh/normalize-ids)
   :rel (fn [[ids] out]
          (cond (nil? ids)  (= out [])
                (coll? ids) (= out (vec ids))
                :else       (= out [ids])))
   :num-tests 200})

;; THEOREM: truncation-info reads only the :carto/dropped metadata, and
;; answers nil when a row vector carries none.
(hst/deftrifecta-from-schema truncation-info-reads-only-metadata
  eh/truncation-info
  {:in  (cio/in #'eh/truncation-info)
   :out (cio/out #'eh/truncation-info)
   :rel (fn [[_rows] out] (nil? out))
   ;; Generated row vectors carry no metadata, so the only reachable output
   ;; is nil and a mutant of it is indistinguishable; the dropped branch is
   ;; exercised by truncation-info-reports-a-dropped-projection below.
   :mutation false
   :num-tests 100})

(deftest truncation-info-reports-a-dropped-projection
  (is (= {:truncated true :dropped 2 :total 5 :authoritative false}
         (eh/truncation-info (with-meta [{:qn "a"}] {:carto/dropped 2 :carto/total 5}))))
  (is (nil? (eh/truncation-info (with-meta [] {:other true})))))

;; =============================================================================
;; Prefetch + row projection
;; =============================================================================

;; THEOREM: prefetch-status is :hit for a key of the map, else :absent when
;; the map vouches for itself, else :unknown.
(hst/deftrifecta-from-schema prefetch-status-reads-key-then-vouch
  eh/prefetch-status
  {:in  (cio/in #'eh/prefetch-status)
   :out (cio/out #'eh/prefetch-status)
   :rel (fn [[prefetched nid] out]
          (= out (cond (contains? prefetched nid)                :hit
                       (:carto/authoritative? (meta prefetched)) :absent
                       :else                                     :unknown)))
   :num-tests 200})

;; THEOREM: entry->row always names the neighbor id and confidence, falls back
;; to the id for the qn when the entry has no qn: tag, and flags a nil entry
;; as missing.
(hst/deftrifecta-from-schema entry-row-keeps-id-and-flags-missing
  eh/entry->row
  {:in  (cio/in #'eh/entry->row)
   :out (cio/out #'eh/entry->row)
   :rel (fn [[entry nid conf _scope] out]
          (and (= nid (:id out))
               (= conf (:confidence out))
               (= (nil? entry) (true? (:missing-entry? out)))
               (if (some #(and (string? %) (.startsWith ^String % "qn:")) (:tags entry))
                 (string? (:qn out))
                 (= nid (:qn out)))))
   :golden-path "test/golden/carto/edge-helpers-entry-row.edn"
   :n-cases 6
   :num-tests 100})

;; THEOREM: prefetched-row goes to the per-id fallback exactly when the batch
;; could not answer (:unknown), and otherwise projects through entry->row.
(hst/deftrifecta-from-schema prefetched-row-falls-back-only-when-unknown
  eh/prefetched-row
  {:in  (cio/in #'eh/prefetched-row)
   :out (cio/out #'eh/prefetched-row)
   :rel (fn [[prefetched row-fn nid conf scope] out]
          (case (eh/prefetch-status prefetched nid)
            :hit     (= out (eh/entry->row (get prefetched nid) nid conf scope))
            :absent  (= out (eh/entry->row nil nid conf scope))
            :unknown (= out (row-fn nid conf scope))))
   :num-tests 200})

;; =============================================================================
;; Predicate builders: their outputs are fns, which carry no schema mutants,
;; so they are pinned by behaviour here.
;; =============================================================================

(deftest predicate-builders-select-by-relation-and-endpoint
  (let [e {:kg-edge/from "a" :kg-edge/to "b" :kg-edge/relation :depends-on}]
    (testing "relation-pred matches the relation and nothing else"
      (is (true? ((eh/relation-pred :depends-on) e)))
      (is (false? ((eh/relation-pred :implements) e)))
      (is (false? ((eh/relation-pred nil) e))))
    (testing "not-endpoint-in? drops an edge whose chosen end is in the set"
      (is (false? ((eh/not-endpoint-in? :kg-edge/from #{"a"}) e)))
      (is (true? ((eh/not-endpoint-in? :kg-edge/to #{"a"}) e)))
      (is (true? ((eh/not-endpoint-in? :kg-edge/from #{}) e))))))

(deftest batch-readers-answer-nil-for-no-ids
  (is (nil? (eh/batch-get-edges-from nil)))
  (is (nil? (eh/batch-get-edges-to [] "hive-carto"))))

(deftest prefetch-entries-of-no-ids-vouches-for-itself
  (let [m (eh/prefetch-entries [nil nil])]
    (is (= {} m))
    (is (= :absent (eh/prefetch-status m "a")))))

;; =============================================================================
;; The gate
;; =============================================================================

(deftest-contract-coverage every-edge-helper-is-contracted
  {:paths  ["src/hive_carto/artisan/carto/read/edge_helpers.clj"]
   :exempt {}})
