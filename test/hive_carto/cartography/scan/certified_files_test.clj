;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.certified-files-test
  "Contract for the per-file freshness certificate — `:certified-files`.

   A hash row asserts \"the index matches this file\". The scan loop may only
   certify a file it PROVED indexed: parsed without error AND every form it
   yielded taken by the embed. A file the pass never pulled, whose parse
   errored, or whose embed silently returned nothing must stay uncertified, so
   its previous hash row is preserved and the next pass still sees it as
   changed."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.diagnostics :as diagnostics]))

;; ---------------------------------------------------------------------------
;; Batch builders — mirror what scan.diagnostics/merge-collected-file produces.
;; ---------------------------------------------------------------------------

(defn- batch
  "Build one pull-batch accumulator from {file-path [qn ...]} pairs."
  [file->qns]
  (reduce-kv (fn [acc fp qns]
               (diagnostics/merge-collected-file
                acc fp (into {} (map (fn [q] [q {:qn q}])) qns)))
             {:entries {} :errors []}
             file->qns))

(defn- pull-from [batches]
  (let [bs (atom (vec batches))]
    (fn [] (when-let [b (first @bs)] (swap! bs rest) b))))

(defn- embed-all [entries]
  (into {} (map (fn [[q _]] [q (str "id-" q)])) entries))

(defn- embed-nothing [_] {})

(def ^:private ok-check (constantly {:level :ok :snapshot {} :heap-pct 10}))

(defn- deps [pull embed mem-check]
  {:pull-batch-fn    pull
   :embed-fn         embed
   :mem-check-fn     mem-check
   :collect-call-fn  (constantly [])
   :collect-proto-fn (constantly [])
   :collect-mxo-fn   (constantly [])
   :write-edges-fn   (fn [es] {:committed (count es) :requested (count es)})
   :n-batches        9})

;; ---------------------------------------------------------------------------
;; The accumulator
;; ---------------------------------------------------------------------------

(deftest merge-collected-file-records-provenance
  (testing "every collected qn is attributed to the file it came from"
    (let [acc (batch {"a.clj" ["a/one" "a/two"] "b.clj" ["b/one"]})]
      (is (= #{"a.clj" "b.clj"} (:parsed-files acc)))
      (is (= {"a/one" "a.clj" "a/two" "a.clj" "b/one" "b.clj"} (:qn->file acc)))
      (is (= #{"a/one" "a/two" "b/one"} (set (keys (:entries acc)))))))

  (testing "a file that yielded no forms is still recorded as parsed"
    (let [acc (batch {"empty.clj" []})]
      (is (= #{"empty.clj"} (:parsed-files acc)))
      (is (= {} (:qn->file acc))))))

(deftest merge-parser-reply-certifies-only-ok-replies
  (testing "an ok reply lands entries AND provenance"
    (let [acc (diagnostics/merge-parser-reply
               {:entries {} :errors []}
               {:adt/variant :result/ok :file "ok.clj" :entries {"ok/f" {}}})]
      (is (= #{"ok.clj"} (:parsed-files acc)))
      (is (= {"ok/f" "ok.clj"} (:qn->file acc)))))

  (testing "an errored reply contributes its message and NOTHING else"
    (let [acc (diagnostics/merge-parser-reply
               {:entries {} :errors []}
               {:adt/variant :result/err :file "bad.clj" :detail "boom"})]
      (is (= ["bad.clj: boom"] (:errors acc)))
      (is (nil? (:parsed-files acc)))
      (is (empty? (:entries acc))))))

;; ---------------------------------------------------------------------------
;; The loop's certificate
;; ---------------------------------------------------------------------------

(deftest fully-indexed-files-certify
  (testing "a file whose every form landed is certified"
    (let [r (scan/scan-project-core*
             (deps (pull-from [(batch {"a.clj" ["a/one"] "b.clj" ["b/one" "b/two"]})])
                   embed-all ok-check))]
      (is (= #{"a.clj" "b.clj"} (:certified-files r))))))

(deftest a-form-less-file-certifies-vacuously
  (testing "empty is a fact about the file, not a failed index"
    (let [r (scan/scan-project-core*
             (deps (pull-from [(batch {"empty.clj" [] "a.clj" ["a/one"]})])
                   embed-all ok-check))]
      (is (= #{"empty.clj" "a.clj"} (:certified-files r))))))

(deftest a-silent-embed-failure-withholds-the-certificate
  (testing "an embed that returned nothing certifies nothing — the defect that
            let a partial scan leave a complete hash baseline"
    (let [r (scan/scan-project-core*
             (deps (pull-from [(batch {"a.clj" ["a/one"] "b.clj" ["b/one"]})])
                   embed-nothing ok-check))]
      (is (= #{} (:certified-files r)))
      (is (empty? (:all-ids r))))))

(deftest a-partial-embed-certifies-only-what-landed
  (testing "a file keeping one unlanded qn is not certified; its sibling is"
    (let [embed-partial (fn [entries]
                          (into {} (comp (filter (fn [[q _]] (= "a/one" q)))
                                         (map (fn [[q _]] [q (str "id-" q)])))
                                entries))
          r (scan/scan-project-core*
             (deps (pull-from [(batch {"a.clj" ["a/one"] "b.clj" ["b/one" "b/two"]})])
                   embed-partial ok-check))]
      (is (= #{"a.clj"} (:certified-files r))))))

(deftest a-parse-error-withholds-only-its-own-file
  (testing "an errored reply's file is uncertified; a sibling in the same batch is not"
    (let [b (-> {:entries {} :errors []}
                (diagnostics/merge-parser-reply
                 {:adt/variant :result/ok :file "good.clj" :entries {"good/f" {}}})
                (diagnostics/merge-parser-reply
                 {:adt/variant :result/err :file "bad.clj" :detail "unreadable"}))
          r (scan/scan-project-core* (deps (pull-from [b]) embed-all ok-check))]
      (is (= #{"good.clj"} (:certified-files r)))
      (is (= ["bad.clj: unreadable"] (:collect-errors r))))))

(deftest a-heap-abort-leaves-unpulled-files-uncertified
  (testing "batches the abort never pulled contribute no certificate"
    (let [checks (atom [{:level :ok :snapshot {} :heap-pct 10}
                        {:level :hard :snapshot {} :heap-pct 99}])
          check  (fn [_] (let [c (first @checks)] (swap! checks rest) c))
          r (scan/scan-project-core*
             (deps (pull-from [(batch {"a.clj" ["a/one"]})
                               (batch {"b.clj" ["b/one"]})
                               (batch {"c.clj" ["c/one"]})])
                   embed-all check))]
      (is (true? (:aborted? r)))
      (is (= #{"a.clj" "b.clj"} (:certified-files r)))
      (is (not (contains? (:certified-files r) "c.clj"))))))

(deftest a-batch-without-provenance-certifies-nothing
  (testing "a caller that does not report parsed files gets the safe answer"
    (let [r (scan/scan-project-core*
             (deps (pull-from [{:entries {"x/one" {}} :errors []}])
                   embed-all ok-check))]
      (is (= #{} (:certified-files r)))
      (is (= 1 (count (:all-ids r)))))))
