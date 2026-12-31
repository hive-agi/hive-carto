;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-dedupe-trifecta-test
  "Trifecta tests for identity-keyed carto dedupe in
   hive-carto.cartography.scan/batch-add-memory-entries-core*.

   Model
   -----
   Identity is `(qname, project-id)`; content is volatile metadata.
   `gen-id-fn` is deterministic — same inputs always yield the same UUID.
   On each scan we look up the existing carto snippet at that id and
   compare content-hashes:

     existing.content-hash = entry.content-hash  =>  HIT  (skip embed)
     differs OR not-exists                       =>  MISS (qdrant upsert
                                                          overwrites payload)

   Crucially, the `qname -> id` map returned by core* is the SAME id for
   hits and misses — it's `(gen-id-fn qname project-id)`, deterministic.
   The split only governs whether `index-fn` is called (cost optimisation).

   Facets
   ------
   - Regression: (a) all-hit ⇒ zero index calls, (b) all-miss ⇒ all
     entries embedded, (c) changed content ⇒ embed at SAME id (upsert),
     (d) `:carto/dedupe-stats` event emitted exactly once with correct
     `{:hits :misses}`.
   - Property: |output map| = |entries|; total-indexed = miss-count.
   - Trifecta: golden snapshot + property totality + mutations for
     always-miss / always-hit broken implementations."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :as tc]
            [hive-carto.cartography.identity :as cid]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Lazy subject reference (loads on first call — allows RED-phase test compile)
;; =============================================================================

(defn- core-fn
  "Resolve hive-carto.cartography.scan/batch-add-memory-entries-core*
   lazily. Throws a clear error if the var is absent (RED phase)."
  [& args]
  (apply (requiring-resolve
           'hive-carto.cartography.scan/batch-add-memory-entries-core*)
         args))

;; =============================================================================
;; Deterministic dep stubs
;;
;; `find-existing-fn` is keyed on id, not content-hash. Test harness models
;; an in-memory qdrant: callers populate `existing-by-id` with snippets that
;; already live at known canonical ids, then we observe what core* does.
;; =============================================================================

(defn- deps
  "Build the injected deps map.

     :existing-by-id atom holding {id -> existing-entry-with-:content-hash}
     :chunks-atom    atom collecting batches passed to index-fn (the
                     write side of qdrant)
     :emitted-atom   atom collecting [event-type payload] events"
  [{:keys [existing-by-id chunks-atom emitted-atom]}]
  {:find-existing-fn (fn [id] (get @existing-by-id id))
   :index-fn         (fn [chunk]
                       (swap! chunks-atom conj (vec chunk)))
   :hash-fn          (fn [content] (str "h-" content))
   :gen-id-fn        cid/canonical-id
   :scope-fn         (fn [tags _pid] (vec tags))
   :emit-fn          (fn [event-type data]
                       (swap! emitted-atom conj [event-type data]))})

(defn- entry-tags
  "Tags a scanned entry (and its already-indexed snapshot) carry for `qname`.
   Shared by `entry` and the pre-existing stub so the tag-superset dedupe
   guard (scan/split-hits-misses) sees new-tags ⊆ existing-tags on a hit."
  [qname]
  ["carto" (str "qn:" qname)])

(defn- entry
  "Build a carto entry map for a qname with given content."
  [qname content]
  {:type "snippet"
   :content content
   :tags (entry-tags qname)
   :duration "long"})

(defn- h
  "Same hashing function the deps stub uses."
  [content] (str "h-" content))

(def ^:private project-id "test-project")

;; =============================================================================
;; Scenario adapter (trifecta subject)
;;
;; Takes a scenario map of:
;;   :entries        — vec of [qname entry] pairs
;;   :pre-existing   — vec of [qname existing-content-string] for snippets
;;                     that already live in qdrant at their canonical ids
;; …and returns a stable summary.
;; =============================================================================

(defn run-scenario
  [{:keys [entries pre-existing] :as _scenario}]
  (let [chunks         (atom [])
        emitted        (atom [])
        ;; Populate the in-memory store with snippets at canonical ids.
        existing-by-id (atom (into {}
                                   (map (fn [[qn content]]
                                          [(cid/canonical-id qn project-id)
                                           {:id (cid/canonical-id qn project-id)
                                            :_qname qn
                                            :content content
                                            :content-hash (h content)
                                            :tags (entry-tags qn)}]))
                                   (or pre-existing [])))
        deps-map       (deps {:existing-by-id existing-by-id
                              :chunks-atom    chunks
                              :emitted-atom   emitted})
        qname->id      (core-fn deps-map entries project-id)]
    {:qname->id      qname->id
     :chunks-indexed (count @chunks)
     :total-indexed  (reduce + (map count @chunks))
     :emitted        @emitted}))

;; =============================================================================
;; Regression: individual invariants
;; =============================================================================

(def ^:private three-entries
  [["a.ns/f" (entry "a.ns/f" "body-f")]
   ["a.ns/g" (entry "a.ns/g" "body-g")]
   ["a.ns/h" (entry "a.ns/h" "body-h")]])

(deftest all-hit-performs-zero-index-calls
  (testing "when every entry's content matches the existing snapshot, index-fn is never called"
    (let [pre-existing [["a.ns/f" "body-f"]
                        ["a.ns/g" "body-g"]
                        ["a.ns/h" "body-h"]]
          out (run-scenario {:entries three-entries :pre-existing pre-existing})]
      (is (zero? (:chunks-indexed out)) "no chunk sent to index-fn")
      (is (zero? (:total-indexed out))  "no entry re-embedded")
      (is (= #{"a.ns/f" "a.ns/g" "a.ns/h"}
             (set (keys (:qname->id out))))
          "every qname resolved to an id")
      (is (= (cid/canonical-id "a.ns/f" project-id)
             (get (:qname->id out) "a.ns/f"))
          "hit qnames map to their canonical id (deterministic)"))))

(deftest all-miss-forces-fresh-insert
  (testing "when no pre-existing snippets, every entry is embedded"
    (let [out (run-scenario {:entries three-entries :pre-existing []})]
      (is (pos? (:chunks-indexed out)) "index-fn called at least once")
      (is (= 3 (:total-indexed out))   "all three entries embedded")
      (is (= #{"a.ns/f" "a.ns/g" "a.ns/h"}
             (set (keys (:qname->id out))))
          "every qname resolved")
      (is (= (cid/canonical-id "a.ns/f" project-id)
             (get (:qname->id out) "a.ns/f"))
          "miss id is the canonical id (NOT a fresh random UUID — that
           was the old behaviour that orphaned KG edges)"))))

(deftest changed-content-upserts-at-same-id
  (testing "changed content embeds again at the SAME canonical id"
    (let [pre-existing [["a.ns/f" "old-body"]]
          entries      [["a.ns/f" (entry "a.ns/f" "new-body")]]
          out          (run-scenario {:entries entries :pre-existing pre-existing})]
      (is (= 1 (:chunks-indexed out)) "changed content re-embedded")
      (is (= 1 (:total-indexed out)))
      (is (= (cid/canonical-id "a.ns/f" project-id)
             (get (:qname->id out) "a.ns/f"))
          "id unchanged across content edit — qdrant upsert overwrites payload"))))

(deftest dedupe-stats-event-emitted-once
  (testing "exactly one :carto/dedupe-stats event with {:hits :misses}"
    (let [pre-existing [["a.ns/f" "body-f"]]   ;; only f matches existing
          out          (run-scenario {:entries three-entries :pre-existing pre-existing})
          stats        (->> (:emitted out)
                            (filter #(= :carto/dedupe-stats (first %)))
                            (map second))]
      (is (= 1 (count stats)) "exactly one dedupe-stats event")
      (is (= {:hits 1 :misses 2} (first stats))
          ":hits=1 :misses=2 — one qname unchanged, two changed-or-new"))))

(deftest deterministic-id-across-runs
  (testing "two independent scans of the same entries produce the same ids"
    (let [out-1 (run-scenario {:entries three-entries :pre-existing []})
          out-2 (run-scenario {:entries three-entries :pre-existing []})]
      (is (= (:qname->id out-1) (:qname->id out-2))
          "identity is deterministic — re-scans don't mint fresh ids"))))

(deftest empty-entries-is-noop
  (testing "empty entries-by-name: 0 chunks, empty map, still emits stats"
    (let [out (run-scenario {:entries [] :pre-existing []})]
      (is (= {} (:qname->id out)))
      (is (zero? (:chunks-indexed out)))
      (let [stats (->> (:emitted out)
                       (filter #(= :carto/dedupe-stats (first %)))
                       (map second))]
        (is (= [{:hits 0 :misses 0}] stats))))))

;; =============================================================================
;; Trifecta subject (stable projection)
;; =============================================================================

(defn subject
  "Stable projection over run-scenario output. Suitable for golden +
   mutation."
  [scenario]
  (let [out          (run-scenario scenario)
        qmap         (:qname->id out)
        pre-existing-qns (set (map first (:pre-existing scenario)))
        ;; A qname is a HIT if there's a pre-existing entry for it AND its
        ;; content matches.
        content-by-qn (into {} (map (fn [[qn e]] [qn (:content e)]))
                            (:entries scenario))
        pre-content   (into {} (:pre-existing scenario))
        hit?         (fn [qn]
                       (and (contains? pre-existing-qns qn)
                            (= (get pre-content qn) (get content-by-qn qn))))
        all-qnames   (vec (keys qmap))
        hits         (->> all-qnames (filter hit?) sort vec)
        misses       (->> all-qnames (remove hit?) sort vec)]
    {:total          (count qmap)
     :chunks-indexed (:chunks-indexed out)
     :total-indexed  (:total-indexed out)
     :hit-qnames     hits
     :miss-qnames    misses
     :stats          (->> (:emitted out)
                          (filter #(= :carto/dedupe-stats (first %)))
                          first
                          second)}))

;; =============================================================================
;; Property generators
;; =============================================================================

(def ^:private gen-qname
  (gen/let [ns-name (gen/elements ["a" "b.c" "d.e.f"])
            fn-name (gen/elements ["foo" "bar" "baz" "qux"])]
    (str ns-name "/" fn-name)))

(def ^:private gen-scenario
  (gen/let [qnames        (gen/fmap (comp vec distinct)
                                    (gen/vector gen-qname 0 8))
            hit-frac      (gen/choose 0 100)]
    (let [entries      (mapv (fn [qn] [qn (entry qn (str "body-" qn))]) qnames)
          cutoff       (int (* (/ hit-frac 100.0) (count qnames)))
          hit-qs       (vec (take cutoff qnames))
          pre-existing (mapv (fn [qn] [qn (str "body-" qn)]) hit-qs)]
      {:entries entries :pre-existing pre-existing})))

;; =============================================================================
;; Property: totality + indexing accounting
;; =============================================================================

(tc/defspec prop-output-size-equals-input-size 50
  (prop/for-all
    [scenario gen-scenario]
    (let [out (run-scenario scenario)
          n   (count (:entries scenario))]
      (= n (count (:qname->id out))))))

(tc/defspec prop-misses-embedded-hits-not 50
  (prop/for-all
    [scenario gen-scenario]
    (let [out      (run-scenario scenario)
          hit-n    (count (:pre-existing scenario))
          n        (count (:entries scenario))]
      (= (- n hit-n) (:total-indexed out)))))

(tc/defspec prop-ids-deterministic 50
  (prop/for-all
    [scenario gen-scenario]
    (let [out-1 (run-scenario scenario)
          out-2 (run-scenario scenario)]
      (= (:qname->id out-1) (:qname->id out-2)))))

;; =============================================================================
;; Trifecta: golden + mutation
;; =============================================================================

(def ^:private cases
  {:all-hit     {:entries     three-entries
                 :pre-existing [["a.ns/f" "body-f"]
                                ["a.ns/g" "body-g"]
                                ["a.ns/h" "body-h"]]}
   :all-miss    {:entries three-entries
                 :pre-existing []}
   :mixed-1-hit {:entries three-entries
                 :pre-existing [["a.ns/f" "body-f"]]}
   :empty       {:entries [] :pre-existing []}})

(deftrifecta batch-dedupe-contract
  hive-carto.cartography.scan-dedupe-trifecta-test/subject
  {:golden-path "test/golden/cartography/scan-dedupe.edn"
   :cases       cases
   :gen           gen-scenario
   :pred          #(and (map? %) (integer? (:total %))
                        (>= (:chunks-indexed %) 0))
   :property-type :pred
   :num-tests     50
   :mutations     [["always-miss" (constantly nil)]
                   ["always-hit"  (fn [id] {:id id :content-hash :hit})]]})
