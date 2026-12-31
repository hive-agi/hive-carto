;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.parser-pool.pool-test
  "Property + invariant tests for the warm parser pool.

   Stubs `outline-fn` deterministically so tests don't depend on
   rewrite-clj or any FS state."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.core.async :as async]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.parser-pool.pool :as pool]
            [hive-carto.cartography.parser-pool.worker :as worker]
            [hive-carto.cartography.parser-pool.protocol :as p]
            [hive-carto.cartography.parser-pool.job :as job]))

;; =============================================================================
;; Stubs
;; =============================================================================

(defn- stub-outline
  "Deterministic outline: one fake form per file."
  [{:keys [file]}]
  {:forms [{:name (str "f-" (Math/abs (hash file)))
            :type :defn
            :body-str (str "(defn f-" (Math/abs (hash file)) " [] :ok)")}]})

(defn- stub-sig [form] (or (:body-str form) "(?)"))

(defn- failing-outline [_] {:error "boom"})

(defn- nil-outline [_] nil)

(defn- make-test-pool
  ([] (make-test-pool 2 stub-outline))
  ([n outline-fn]
   (pool/make-pool {:worker-count n
                    :outline-fn outline-fn
                    :signature-fn stub-sig})))

(defn name-tags-from-outline
  [[ns-name form-name file]]
  (let [entries (worker/collect-from-outline
                 {:outline {:forms [{:name form-name :type :defn :body-str "(defn x [])"}]}
                  :ns-name ns-name
                  :signature-fn stub-sig
                  :file file})
        qn      (str ns-name "/" form-name)]
    (:tags (get entries qn))))

(def ^:private gen-name-tag-case
  (gen/tuple (gen/elements ["demo.core" "demo.scratch" "demo.core-test"])
             (gen/elements ["src-fn" "test-helper" "dev-helper"])
             (gen/elements ["src/demo/core.clj"
                            "test/demo/core_test.clj"
                            "dev/demo/scratch.clj"])))

(defn- has-local-name-tag?
  [tags]
  (boolean (some #(str/starts-with? % "name:") tags)))

(deftrifecta parser-worker-name-tag-contract
  hive-carto.cartography.parser-pool.pool-test/name-tags-from-outline
  {:gen gen-name-tag-case
   :pred has-local-name-tag?
   :mutations [["drops-name-tag"
                (fn [[ns-name form-name file]]
                  (remove #(str/starts-with? % "name:")
                          (name-tags-from-outline [ns-name form-name file])))]]
   :assert (fn []
             (is (has-local-name-tag?
                  (name-tags-from-outline ["demo.scratch" "dev-helper"
                                           "dev/demo/scratch.clj"]))))})

;; =============================================================================
;; Lifecycle invariants
;; =============================================================================

(deftest start-stop-is-clean
  (testing "make-pool then drain! produces zero-leak stats"
    (let [pool (make-test-pool)
          stats-before (p/stats pool)
          final (p/drain! pool)]
      (is (= 2 (:workers stats-before)))
      (is (= 0 (:in-flight stats-before)))
      (is (= 0 (:submitted final)))
      (is (= 0 (:completed final))))))

(deftest drain-is-idempotent
  (testing "calling drain! twice does not error"
    (let [pool (make-test-pool)]
      (p/drain! pool)
      (let [s2 (p/drain! pool)]
        (is (zero? (:in-flight s2)))))))

(deftest submit-after-drain-throws
  (let [pool (make-test-pool)
        _ (p/drain! pool)
        reply-ch (async/chan 1)
        j (job/->job "x.clj" "x" :rid reply-ch)]
    (is (thrown? clojure.lang.ExceptionInfo (p/submit! pool j)))))

;; =============================================================================
;; Round-trip correctness
;; =============================================================================

(deftest single-job-round-trip
  (let [pool (make-test-pool)
        reply-chs (pool/submit-batch! pool {"a.clj" "test.a"})
        {:keys [entries errors]} (pool/collect-batch! pool reply-chs)]
    (p/drain! pool)
    (is (= 1 (count entries)))
    (is (empty? errors))
    (is (every? #(= "snippet" (:type %)) (vals entries)))
    (is (every? (fn [[qn entry]]
                  (contains? (set (:tags entry))
                             (str "name:" (last (str/split qn #"\/")))))
                entries))))

(deftest error-result-on-nil-outline
  (let [pool (make-test-pool 2 nil-outline)
        reply-chs (pool/submit-batch! pool {"missing.clj" "test"})
        {:keys [entries errors]} (pool/collect-batch! pool reply-chs)]
    (p/drain! pool)
    (is (empty? entries))
    (is (= 1 (count errors)))
    (is (re-find #"missing.clj" (first errors)))))

(deftest error-result-on-parse-error
  (let [pool (make-test-pool 2 failing-outline)
        reply-chs (pool/submit-batch! pool {"bad.clj" "test"})
        {:keys [entries errors]} (pool/collect-batch! pool reply-chs)]
    (p/drain! pool)
    (is (empty? entries))
    (is (= 1 (count errors)))
    (is (re-find #"boom" (first errors)))))

;; =============================================================================
;; Property: every submission yields exactly one result
;; =============================================================================

(defspec no-message-loss 30
  (prop/for-all [files (gen/vector (gen/such-that seq gen/string-alphanumeric) 1 25)]
    (let [file-ns (into {} (map-indexed (fn [i f]
                                          [(str f i ".clj") (str "ns" i)])
                                        files))
          pool (make-test-pool)
          reply-chs (pool/submit-batch! pool file-ns)
          {:keys [entries errors]} (pool/collect-batch! pool reply-chs)
          stats (p/stats pool)
          _ (p/drain! pool)]
      (and (= (count file-ns) (count reply-chs))
           (= (count file-ns) (+ (count entries) (count errors)))
           (= (count file-ns) (:submitted stats))
           (= (count file-ns) (:completed stats))
           (zero? (:in-flight stats))))))

;; =============================================================================
;; Property: FIFO under single-worker config
;; =============================================================================

(defspec fifo-single-worker 20
  (prop/for-all [n (gen/choose 1 15)]
    (let [order-atom (atom [])
          ordering-outline (fn [{:keys [file]}]
                             (swap! order-atom conj file)
                             (stub-outline {:file file}))
          pool (pool/make-pool {:worker-count 1
                                :outline-fn ordering-outline
                                :signature-fn stub-sig})
          file-ns (into (sorted-map)
                        (map (fn [i] [(str "f" i ".clj") (str "ns" i)])
                             (range n)))
          reply-chs (pool/submit-batch! pool file-ns)
          _ (pool/collect-batch! pool reply-chs)
          _ (p/drain! pool)
          submitted (mapv first file-ns)
          processed @order-atom]
      (= submitted processed))))
