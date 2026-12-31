;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.perfile-hash-trifecta-test
  "RED→GREEN tests for per-file cartography hash storage.

   Motivation: the old single-blob implementation rewrote the entire
   {file-path → sha} map on every hash update. Symptoms:
     - add-memory-entry! accumulated duplicates (no upsert),
     - concurrent scans raced on whole-map writes,
     - impossible to update one file's hash without rewriting all.

   New model: one carto entry per file. Tags:
     [\"carto\" \"hash\" (str \"file:\" path)]
   Content: sha256 hex of the file. Upsert via existing-entry delete +
   insert (single-file granularity). Removal on absent paths. Legacy
   blob tagged [\"carto\" \"hashes\"] is deleted on first write (migration).

   Facets:
     - Regression: roundtrip, upsert-same-hash-noop, upsert-changed-hash-replace,
       removal, legacy-blob-migration, event emission.
     - Property: idempotence — store(store(m)) == store(m) in terms of
       externally observable per-file map.
     - Trifecta (deftrifecta): golden + totality + mutation around the
       {file → sha} map reproduced from the store after a write.

   No real backend — tests drive an in-memory store stub."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Lazy var refs — test namespace loads even in RED phase (before vars exist)
;; =============================================================================

(defn- store-hashes!*
  "Bulk upsert under test: (fn [store file-hashes project-id] → summary-map)."
  [& args]
  (apply (requiring-resolve
           'hive-carto.cartography.scan/store-hashes!*)
         args))

(defn- entry-file-path
  "Extract file-path from a carto per-file hash entry's :tags."
  [entry]
  ((requiring-resolve
     'hive-carto.cartography.scan/entry-file-path)
   entry))

;; =============================================================================
;; In-memory store stub
;; =============================================================================

(defn- make-stub
  "Build a store-hashes!* store argument backed by an in-memory atom.
   Returns {:state atom, :query fn, :add! fn, :delete! fn}.
   The :state atom is exposed so tests can assert over the raw entries."
  []
  (let [state (atom {:entries [] :next 0})]
    {:state   state
     :query   (fn [tags]
                (filterv
                  (fn [e]
                    (every? (set (:tags e)) tags))
                  (:entries @state)))
     :add!    (fn [entry]
                (let [id (str "id-" (:next @state))]
                  (swap! state
                         #(-> %
                              (update :next inc)
                              (update :entries conj
                                      (assoc entry :id id))))
                  id))
     :delete! (fn [id]
                (swap! state update :entries
                       (fn [es] (filterv #(not= id (:id %)) es)))
                nil)}))

(defn- perfile-entries
  "Return current per-file hash entries (tag \"hash\" present)."
  [stub]
  (filterv (fn [e] (some #{"hash"} (:tags e)))
           (:entries @(:state stub))))

(defn- legacy-entries
  "Return current legacy-blob entries (tag \"hashes\" present)."
  [stub]
  (filterv (fn [e] (some #{"hashes"} (:tags e)))
           (:entries @(:state stub))))

(defn- current-perfile-map
  "Reconstruct {file-path → sha} from the stub's current state."
  [stub]
  (reduce
    (fn [acc e]
      (if-let [fp (entry-file-path e)]
        (assoc acc fp (:content e))
        acc))
    {}
    (perfile-entries stub)))

;; =============================================================================
;; (a) Roundtrip — one entry per file
;; =============================================================================

(deftest roundtrip-one-entry-per-file
  (testing "store-hashes!* creates exactly one entry per file; read reproduces input"
    (let [stub   (make-stub)
          hashes {"/a.clj" "h1" "/b.clj" "h2" "/c.clj" "h3"}]
      (store-hashes!* stub hashes "pid")
      (is (= hashes (current-perfile-map stub))
          "each file maps to its sha via a dedicated entry")
      (is (= 3 (count (perfile-entries stub)))
          "exactly N entries for N files"))))

(deftest roundtrip-empty-map
  (testing "empty input produces empty state"
    (let [stub (make-stub)]
      (store-hashes!* stub {} "pid")
      (is (empty? (perfile-entries stub)))
      (is (= {} (current-perfile-map stub))))))

(deftest roundtrip-entry-shape
  (testing "per-file entry has tags [\"carto\" \"hash\" \"file:<path>\"] and :content=sha"
    (let [stub (make-stub)]
      (store-hashes!* stub {"/x.clj" "deadbeef"} "pid")
      (let [e (first (perfile-entries stub))
            tags (set (:tags e))]
        (is (contains? tags "carto"))
        (is (contains? tags "hash"))
        (is (contains? tags "file:/x.clj"))
        (is (= "deadbeef" (:content e)))
        (is (= "snippet" (:type e)))))))

;; =============================================================================
;; (b) Upsert — re-storing same path does not duplicate
;; =============================================================================

(deftest upsert-same-hash-is-noop
  (testing "re-storing identical map produces zero new entries"
    (let [stub   (make-stub)
          hashes {"/a.clj" "h1" "/b.clj" "h2"}]
      (store-hashes!* stub hashes "pid")
      (let [before (count (:entries @(:state stub)))]
        (store-hashes!* stub hashes "pid")
        (let [after (count (:entries @(:state stub)))]
          (is (= before after)
              "idempotent: no duplicates on repeat")
          (is (= hashes (current-perfile-map stub))))))))

(deftest upsert-changed-hash-replaces-entry
  (testing "updating a file's hash replaces its entry (no duplicates)"
    (let [stub (make-stub)]
      (store-hashes!* stub {"/a.clj" "h1"} "pid")
      (store-hashes!* stub {"/a.clj" "h2"} "pid")
      (let [entries (filterv
                      (fn [e] (some #{"file:/a.clj"} (:tags e)))
                      (:entries @(:state stub)))]
        (is (= 1 (count entries))
            "still one entry for /a.clj after hash change")
        (is (= "h2" (:content (first entries)))
            "entry content is the new hash")))))

(deftest upsert-preserves-untouched-files
  (testing "updating one file does not touch other files' entries"
    (let [stub (make-stub)]
      (store-hashes!* stub {"/a.clj" "h1" "/b.clj" "h2"} "pid")
      (let [b-id-before (:id (first (filterv
                                      #(some #{"file:/b.clj"} (:tags %))
                                      (perfile-entries stub))))]
        (store-hashes!* stub {"/a.clj" "h1-NEW" "/b.clj" "h2"} "pid")
        (let [b-id-after (:id (first (filterv
                                       #(some #{"file:/b.clj"} (:tags %))
                                       (perfile-entries stub))))]
          (is (= b-id-before b-id-after)
              "unchanged file keeps its original entry id (not delete+reinsert)"))))))

;; =============================================================================
;; (c) File removal — paths absent from new map are deleted
;; =============================================================================

(deftest file-removal-deletes-entry
  (testing "files absent from new map are deleted"
    (let [stub (make-stub)]
      (store-hashes!* stub {"/a.clj" "h1" "/b.clj" "h2"} "pid")
      (store-hashes!* stub {"/a.clj" "h1"} "pid")
      (is (= {"/a.clj" "h1"} (current-perfile-map stub))
          "/b.clj removed from store"))))

(deftest file-removal-empty-map-clears-all
  (testing "passing empty map deletes every per-file entry"
    (let [stub (make-stub)]
      (store-hashes!* stub {"/a.clj" "h1" "/b.clj" "h2"} "pid")
      (store-hashes!* stub {} "pid")
      (is (empty? (perfile-entries stub))))))

;; =============================================================================
;; (d) Legacy blob migration
;; =============================================================================

(deftest legacy-blob-removed-on-write
  (testing "legacy single-blob entry is deleted on any store-hashes!* call"
    (let [stub (make-stub)]
      ;; Seed legacy blob directly.
      ((:add! stub) {:type     "snippet"
                     :content  (pr-str {"/legacy.clj" "hL"})
                     :tags     ["carto" "hashes"]
                     :duration "long"})
      (is (seq (legacy-entries stub))
          "legacy blob present before write")
      (store-hashes!* stub {"/a.clj" "h1"} "pid")
      (is (empty? (legacy-entries stub))
          "legacy blob removed after write")
      (is (= {"/a.clj" "h1"} (current-perfile-map stub))
          "per-file map set correctly"))))

(deftest legacy-blob-migration-reports-flag
  (testing "summary :migrated? is true when a legacy blob was removed"
    (let [stub (make-stub)]
      ((:add! stub) {:type     "snippet"
                     :content  (pr-str {})
                     :tags     ["carto" "hashes"]
                     :duration "long"})
      (let [r (store-hashes!* stub {"/a.clj" "h1"} "pid")]
        (is (true? (:migrated? r)))))))

(deftest legacy-blob-absent-migration-flag-false
  (testing "without a legacy blob, :migrated? is false"
    (let [stub (make-stub)
          r    (store-hashes!* stub {"/a.clj" "h1"} "pid")]
      (is (false? (:migrated? r))))))

;; =============================================================================
;; Summary map shape
;; =============================================================================

(deftest summary-counts-added-updated-deleted
  (testing "summary map reports added / updated / deleted counts"
    (let [stub (make-stub)]
      (let [r (store-hashes!* stub {"/a.clj" "h1" "/b.clj" "h2"} "pid")]
        (is (= 2 (:added r)))
        (is (= 0 (:updated r)))
        (is (= 0 (:deleted r))))
      (let [r (store-hashes!* stub {"/a.clj" "hX"} "pid")]
        (is (= 0 (:added r)))
        (is (= 1 (:updated r)))
        (is (= 1 (:deleted r)))))))

;; =============================================================================
;; Property: idempotence — store(store(m)) ≡ store(m) (observable state)
;; =============================================================================

(def ^:private gen-hex
  (gen/fmap #(apply str %)
            (gen/vector (gen/elements [\0 \1 \2 \3 \4 \5 \6 \7 \8 \9
                                       \a \b \c \d \e \f])
                        4 12)))

(def ^:private gen-path
  (gen/fmap #(str "/" %)
            (gen/not-empty gen/string-alphanumeric)))

(def ^:private gen-hash-map
  (gen/map gen-path gen-hex {:max-elements 10}))

(tc/defspec prop-idempotent-store-then-store 40
  ;; Property: storing the same map twice produces the same externally
  ;; observable per-file map as storing it once.
  (prop/for-all
    [m gen-hash-map]
    (let [stub (make-stub)]
      (store-hashes!* stub m "pid")
      (let [snap1 (current-perfile-map stub)]
        (store-hashes!* stub m "pid")
        (let [snap2 (current-perfile-map stub)]
          (and (= m snap1) (= snap1 snap2)))))))

(tc/defspec prop-no-duplicate-entries 40
  ;; Property: after any sequence of stores, count of per-file entries
  ;; equals count of files in the final map.
  (prop/for-all
    [m1 gen-hash-map
     m2 gen-hash-map]
    (let [stub (make-stub)]
      (store-hashes!* stub m1 "pid")
      (store-hashes!* stub m2 "pid")
      (= (count m2) (count (perfile-entries stub))))))

(tc/defspec prop-roundtrip-total 40
  ;; Property: reading back after a single write yields the exact input.
  (prop/for-all
    [m gen-hash-map]
    (let [stub (make-stub)]
      (store-hashes!* stub m "pid")
      (= m (current-perfile-map stub)))))

;; =============================================================================
;; Trifecta: roundtrip contract via deftrifecta
;;
;;   Subject: (fn [m] → reconstructed-map) — m goes in, equivalent m comes out.
;;   Golden cases pin representative shapes; totality predicate; mutation
;;   kills ensure the contract is load-bearing.
;; =============================================================================

(defn run-roundtrip
  "Adapter: store the map through the stub, then read per-file map back.
   Used as the trifecta subject so mutations that rebind this var propagate."
  [m]
  (let [stub (make-stub)]
    (store-hashes!* stub m "pid")
    (current-perfile-map stub)))

(deftrifecta perfile-hash-roundtrip-contract
  hive-carto.cartography.perfile-hash-trifecta-test/run-roundtrip
  {:golden-path "test/golden/cartography/perfile-hash-roundtrip.edn"
   :cases       {:empty   {}
                 :single  {"/a.clj" "deadbeef"}
                 :three   {"/a.clj" "h1"
                           "/b.clj" "h2"
                           "/c.clj" "h3"}}
   :gen           gen-hash-map
   :pred          map?
   :property-type :pred
   :num-tests     40
   :mutations     [["always-empty"  (fn [_] {})]
                   ["drop-first"    (fn [m] (if (seq m)
                                              (dissoc m (first (keys m)))
                                              m))]
                   ["scramble-vals" (fn [m] (into {} (map (fn [[k _]]
                                                            [k "XX"])
                                                          m)))]]})
