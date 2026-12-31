;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.store.blobs-test
  "Schema-derived facets for the content-addressed snapshot blob store.

   `snapshot->refs+blobs` and `hash-content` are pure. `refs->snapshot` takes
   the store's `query-fn` port; the facets inject a stub that answers the one
   query it issues (blob content by hash) from the blobs the dehydration
   produced, so dehydrate -> rehydrate is checked without a database."
  (:require [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.store.blobs :as blobs]
            [hive-carto.test-support.contract-io :as cio]))

(def ^:private absent blobs/absent-sentinel)

(def ^:private gen-content
  "Snapshot values: real content (a small pool, so identical content recurs
   and dedup is exercised), the ::absent sentinel, or a legacy odd value."
  (gen/frequency [[6 (gen/elements ["(ns a)" "(ns b)\n(defn f [] 1)" "" "ü-utf8"])]
                  [2 (gen/return absent)]
                  [1 (gen/return 42)]]))

(def ^:private gen-snapshot
  (gen/one-of [(gen/return nil)
               (gen/map (gen/elements ["/a.clj" "/b.clj" "/c.clj" "/d.clj"]) gen-content
                        {:max-elements 4})]))

(defn- query-stub
  "A `query-fn` that answers `resolve-blob`'s datalog query (content by hash)
   from `blob-list`, as the store's `query` would from interned blobs."
  [blob-list]
  (let [by-hash (into {} (map (juxt :blob/hash :blob/content)) blob-list)]
    (fn [_q h] (get by-hash h))))

;; THEOREM: the hash is a pure function of the content.
(hst/deftrifecta-from-schema hash-content-is-deterministic
  blobs/hash-content
  {:in  (cio/in #'blobs/hash-content)
   :out (cio/out #'blobs/hash-content)
   :rel (fn [[s] out] (= out (blobs/hash-content (str s))))
   :golden-path "test/golden/action-algebra/blobs-hash-content.edn"
   :n-cases 4
   :num-tests 100})

;; THEOREM: dehydration keeps every path; string content becomes a hash ref
;; whose blob carries that content and its UTF-8 byte count; the sentinel and
;; legacy values pass through unchanged.
(hst/deftrifecta-from-schema dehydration-keeps-every-path
  blobs/snapshot->refs+blobs
  {:in  [:cat [:and {:gen/gen gen-snapshot} blobs/Snapshot]]
   :out (cio/out #'blobs/snapshot->refs+blobs)
   :rel (fn [[snap] {:keys [refs blobs]}]
          (let [by-hash (into {} (map (juxt :blob/hash identity)) blobs)]
            (and (= (set (keys (or snap {}))) (set (keys refs)))
                 (every? (fn [[p v]]
                           (if (string? v)
                             (let [b (by-hash (:blob/hash (get refs p)))]
                               (and (= v (:blob/content b))
                                    (= (count (.getBytes ^String v "UTF-8")) (:blob/byte-count b))))
                             (= v (get refs p))))
                         snap))))
   :golden-path "test/golden/action-algebra/blobs-dehydrate.edn"
   :n-cases 5
   :num-tests 200})

;; THEOREM: rehydrating with a query-fn that knows the interned blobs restores
;; the snapshot exactly (nil snapshot -> {}).
(hst/deftrifecta-from-schema rehydration-inverts-dehydration
  blobs/refs->snapshot
  {:in  [:cat {:gen/gen (gen/fmap (fn [snap]
                                    (let [{:keys [refs blobs]} (blobs/snapshot->refs+blobs snap)]
                                      [(query-stub blobs) refs]))
                                  gen-snapshot)}
         ifn? blobs/Snapshot]
   :out (cio/out #'blobs/refs->snapshot)
   :rel (fn [[qf refs] out]
          (and (= (set (keys refs)) (set (keys out)))
               (every? (fn [[p v]]
                         (if (and (map? v) (:blob/hash v))
                           (= (qf nil (:blob/hash v)) (get out p))
                           (= v (get out p))))
                       refs)))
   ;; The input carries a stub fn: a golden snapshot of it would not be
   ;; canonical EDN, so this facet is property + mutation only.
   :num-tests 200})
