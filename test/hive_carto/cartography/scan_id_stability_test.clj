;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-id-stability-test
  "Regression suite for the carto-id contract.

   History
   -------
   - kanban 20260418140142: scan emitted timestamped ids like
     `20260423163147-3ae1fbf1`; qdrant coerced them via `nameUUIDFromBytes`,
     so the id scan returned and the id qdrant stored diverged. KG edges
     pointed at nothing.
   - 2026-05-03: scan emitted FRESH `random-uuid` per call. Same qn re-scanned
     produced different ids each run; KG edges to old ids became orphans.
     `scan-project!` accumulated 68 duplicate qdrant entries before the bug
     was root-caused.

   Current contract
   ----------------
   1. `generate-entry-id` is 2-arity: `(generate-entry-id qname project-id)`
   2. The id is a deterministic UUID v5 over `(qname, project-id)` (see
      `hive-carto.cartography.identity`).
   3. The id passes through qdrant's `->uuid-id` byte-identical (it's
      already a UUID).
   4. Re-scanning the same `(qname, project-id)` returns the SAME id
      across processes, machines, days. KG edges keyed on this id stay
      valid forever (until the qn is renamed or the scope changes)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.test-support.carto-isolation :as iso]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.scan.digest])
  (:import [java.util UUID]))

;; =============================================================================
;; Reach into the private scan vars without triggering clj-kondo warnings
;; =============================================================================

(def ^:private generate-entry-id
  (deref #'hive-carto.cartography.scan.digest/generate-entry-id))

(defn- ->uuid-id
  "The point-id coercion a UUID-keyed vector store applies on write: parse the
   id as a UUID, else hash its UTF-8 bytes into a deterministic name-UUID.

   Stated here rather than reached for in a backend so this suite names no
   vendor; `coercion-agrees-with-any-adapter-present` discharges the fidelity
   claim against a concrete adapter whenever the classpath carries one."
  [id-str]
  (try
    (UUID/fromString id-str)
    (catch Throwable _
      (UUID/nameUUIDFromBytes (.getBytes (str id-str) "UTF-8")))))

(deftest coercion-agrees-with-any-adapter-present
  (testing "the local coercion is byte-identical to a real store adapter's"
    (if-let [adapter (try (requiring-resolve 'hive-qdrant.store/->uuid-id)
                          (catch Throwable _ nil))]
      (doseq [s ["a/b" "20260423163147-3ae1fbf1" (str (random-uuid)) "α/β"]]
        (is (= (adapter s) (->uuid-id s))
            (str "coercion drifted from the adapter on " (pr-str s))))
      ;; One line: the SKIP text is what CI greps, so it must not wrap.
      (iso/skip-note!
       "coercion-agrees-with-any-adapter-present"
       "no vector-store adapter on this classpath (hive-qdrant is local.deps.edn only, gitignored)"))))

;; =============================================================================
;; Unit: a scan id passes through qdrant coercion unchanged
;; =============================================================================

(deftest generate-entry-id-returns-uuid-string
  (testing "scan ids are parseable as UUIDs"
    (doseq [[qn pid] [["a/b" "p"]
                       ["x.y.z/fn-name" "hive-knowledge"]
                       ["α/β" "γ"]]]
      (let [id (generate-entry-id qn pid)]
        (is (string? id))
        (is (uuid? (UUID/fromString id))
            (str "scan id must parse as UUID — got " id))))))

(deftest scan-id-stable-under-qdrant-coercion
  (testing "every scan id survives qdrant's ->uuid-id coercion byte-for-byte"
    (doseq [[qn pid] [["a/b" "p"]
                       ["x.y.z/fn-name" "hive-knowledge"]
                       ["α/β" "γ"]]]
      (let [id      (generate-entry-id qn pid)
            coerced (str (->uuid-id id))]
        (is (= id coerced)
            (str "id mismatch: scan=" id " qdrant=" coerced
                 " — edges will reference non-existent snippets"))))))

(deftest scan-id-deterministic-across-calls
  (testing "same (qn, project-id) ⇒ same id, every time"
    (doseq [[qn pid] [["foo.bar/baz" "scope-a"]
                       ["a/b" "scope-a"]
                       ["a/b" "scope-b"]]]
      (let [id-1 (generate-entry-id qn pid)
            id-2 (generate-entry-id qn pid)
            id-3 (generate-entry-id qn pid)]
        (is (= id-1 id-2 id-3)
            (str "non-deterministic id — KG edges would orphan on re-scan"))))))

(deftest scan-id-distinct-across-qnames
  (testing "different qnames produce different ids in the same scope"
    (let [a (generate-entry-id "ns/foo" "scope")
          b (generate-entry-id "ns/bar" "scope")]
      (is (not= a b)))))

(deftest scan-id-distinct-across-scopes
  (testing "same qname in different scopes produces different ids"
    (let [a (generate-entry-id "ns/foo" "scope-a")
          b (generate-entry-id "ns/foo" "scope-b")]
      (is (not= a b)))))

;; =============================================================================
;; Property: the all-ids invariant
;;
;; For any batch of entries, the {qname -> id} map returned by
;; `batch-add-memory-entries-core*` must equal (by value-set) the set of ids
;; the qdrant backend would actually store as point ids.
;; =============================================================================

(tc/defspec all-ids-map-matches-stored-ids 30
  (prop/for-all
   [qnames (gen/vector-distinct
            (gen/fmap (fn [[ns nm]] (str "demo.ns" ns "/fn" nm))
                      (gen/tuple (gen/choose 0 99) (gen/choose 0 99)))
            {:min-elements 1 :max-elements 10})]
   (let [entries   (into {}
                         (map (fn [q] [q {:content (str "(defn " q " [] :ok)")
                                          :tags    ["carto"]}]))
                         qnames)
         stored    (atom {})
         index-fn  (fn [chunk]
                     (doseq [e chunk]
                       ;; qdrant backend stores under ->uuid-id of the passed :id
                       (swap! stored assoc (str (->uuid-id (:id e))) e)))
         all-ids   (scan/batch-add-memory-entries-core*
                    {:find-existing-fn (constantly nil)
                     :index-fn          index-fn
                     :hash-fn           (fn [c] (str "h-" (hash c)))
                     :gen-id-fn         generate-entry-id
                     :scope-fn          (fn [tags _pid] tags)
                     :emit-fn           nil}
                    entries
                    "test-project")]
     (and
      ;; (1) every qname got an id
      (= (set qnames) (set (keys all-ids)))
      ;; (2) every returned id is byte-equal to a stored id — the core
      ;; invariant that keeps KG edges valid
      (= (set (vals all-ids)) (set (keys @stored)))
      ;; (3) ids are proper UUIDs
      (every? (fn [id] (try (UUID/fromString id) true
                            (catch Throwable _ false)))
              (vals all-ids))
      ;; (4) ids are deterministic under canonical-id (no random source)
      (= (set (vals all-ids))
         (set (map #(cid/canonical-id % "test-project") qnames)))))))

;; =============================================================================
;; Anti-regression: a timestamped id would BREAK the invariant
;;
;; If someone re-points gen-id-fn back at the old protocols.memory/generate-id
;; (which returns "20260423163147-3ae1fbf1"-style strings), the coerced UUID
;; diverges from the scan id and edges become orphan. This test proves the
;; failure mode that motivated the fix is actually detectable.
;; =============================================================================

(deftest timestamped-id-would-diverge
  (testing "timestamped ids DO NOT survive qdrant coercion (proves regression guard)"
    (let [ts-id  "20260423163147-3ae1fbf1"
          hashed (str (->uuid-id ts-id))]
      (is (not= ts-id hashed)
          "a timestamped id must hash to a different UUID — if this ever
           becomes equal, the anti-regression claim is wrong")
      (is (uuid? (UUID/fromString hashed))
          "coercion must always yield a parseable UUID"))))

(deftest random-uuid-would-not-be-deterministic
  (testing "random-uuid violates the determinism contract"
    (let [a (str (random-uuid))
          b (str (random-uuid))]
      (is (not= a b)
          "two random-uuids should differ — proves the regression class"))))
