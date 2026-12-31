;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.sentinel-test
  "Property tests for cartography.sentinel — round-trip, verify-mismatch,
   clear+rewrite, corrupt-edn handling, atomic-write idempotence.

   Generators are bounded (small alphanumeric strings, fixed backend
   keyword set #{:qdrant :chroma :milvus}) — no flakes. 100 samples per
   property (test.check default).

   Sandbox: per-test temp file under java.io.tmpdir. Fixture deletes
   stale leftovers."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-carto.cartography.sentinel :as sentinel]))

;; ---- Sandbox fixture -------------------------------------------------------

(def ^:private tmp-root
  (str (System/getProperty "java.io.tmpdir") "/carto-sentinel-prop-test"))

(defn- ensure-tmp-root []
  (.mkdirs (io/file tmp-root)))

(defn- clean-tmp-root []
  (when (.exists (io/file tmp-root))
    (doseq [^java.io.File f (reverse (file-seq (io/file tmp-root)))]
      (.delete f))))

(use-fixtures :each
  (fn [t] (clean-tmp-root) (ensure-tmp-root) (try (t) (finally (clean-tmp-root)))))

(defn- fresh-path []
  (str tmp-root "/sentinel-" (System/nanoTime) "-" (rand-int 1000000) ".edn"))

;; ---- Generators ------------------------------------------------------------

(def gen-backend
  (gen/elements #{:qdrant :chroma :milvus}))

(def gen-collection
  (gen/such-that seq (gen/resize 16 gen/string-alphanumeric)))

(def gen-sentinel-input
  "Caller-shaped {:backend kw :collection str}. write! materializes
   :slot/:written-at/:hostname via make-payload."
  (gen/let [backend    gen-backend
            collection gen-collection]
    {:backend backend :collection collection}))

;; ---- Properties ------------------------------------------------------------

(defspec round-trip-write-then-read 100
  (prop/for-all [input gen-sentinel-input]
    (let [path    (fresh-path)
          payload (sentinel/make-payload input)
          w       (sentinel/write! path payload)
          rd      (sentinel/read! path)]
      (and (r/ok? w) (r/ok? rd) (= payload (:ok rd))))))

(defspec verify-matches-equality 100
  (prop/for-all [a gen-backend
                 b gen-backend
                 collection gen-collection]
    (let [path    (fresh-path)
          payload (sentinel/make-payload {:backend a :collection collection})
          _       (sentinel/write! path payload)
          v       (sentinel/verify! path b)]
      ;; verify! :ok iff backends equal
      (= (= a b) (r/ok? v)))))

(defspec clear-then-rewrite-clean 100
  (prop/for-all [input1 gen-sentinel-input
                 input2 gen-sentinel-input]
    (let [path (fresh-path)
          p1   (sentinel/make-payload input1)
          p2   (sentinel/make-payload input2)
          _    (sentinel/write! path p1)
          c    (sentinel/clear! path)
          w2   (sentinel/write! path p2)
          rd   (sentinel/read! path)]
      (and (r/ok? c) (r/ok? w2) (r/ok? rd) (= p2 (:ok rd))))))

(defspec atomic-write-idempotent 100
  (prop/for-all [input gen-sentinel-input]
    (let [path    (fresh-path)
          payload (sentinel/make-payload input)
          w1      (sentinel/write! path payload)
          w2      (sentinel/write! path payload)
          rd      (sentinel/read! path)]
      (and (r/ok? w1) (r/ok? w2) (r/ok? rd) (= payload (:ok rd))))))

;; ---- Corrupt-EDN deterministic test (no throw) -----------------------------

(deftest corrupt-edn-handling
  (testing "non-EDN bytes → :err :sentinel-corrupt without throwing"
    (let [path (fresh-path)]
      (spit path "not { valid edn ][")
      (let [result (sentinel/read! path)]
        (is (r/err? result))
        (is (= :sentinel-corrupt (:error result))))))
  (testing "valid EDN, wrong shape → :err :sentinel-corrupt"
    (let [path (fresh-path)]
      (spit path (pr-str {:not :a-sentinel}))
      (let [result (sentinel/read! path)]
        (is (r/err? result))
        (is (= :sentinel-corrupt (:error result)))))))

(deftest missing-file-yields-sentinel-missing
  (testing "absent file → :err :sentinel-missing (distinct from corrupt)"
    (let [path   (fresh-path)
          result (sentinel/read! path)]
      (is (r/err? result))
      (is (= :sentinel-missing (:error result))))))
