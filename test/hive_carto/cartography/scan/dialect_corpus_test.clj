;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.dialect-corpus-test
  "Every Clojure dialect carto claims to index is actually indexed.

   The corpus is `test/conformance/dialects`: one file per dialect, each an
   `ns` plus one marker `defn`, identical but for the extension. That shape is
   the whole instrument, because a missing marker names its dialect and nothing
   else can be blamed for it.

   Written 2026-09-14 after `.cljd` was absent from the index for as long as
   the dialect registry said it was present. It was claimed by the analyzer
   half, dropped by two hand-written `#\"\\.clj[cs]?$\"` literals, and excluded
   from the fs-walk half by construction, so four tiers each declined correctly
   and the file fell through all of them in silence.

   The expected set is DERIVED from `clojure-syntax-exts`, so this suite fails
   in both directions: a dialect registered with no corpus file, and a corpus
   file no dialect owns. A literal list here would have to be edited to stay
   green, which is how the gap survived the first time."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.propagation.common :as pcommon]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-shape.fs.source-exts :as ext]))

(def ^:private corpus-dir
  (io/file "test/conformance/dialects/src/conformance"))

(defn- corpus-files []
  (when (.isDirectory corpus-dir)
    (->> (.listFiles corpus-dir)
         (filter #(.isFile ^java.io.File %))
         (map #(.getName ^java.io.File %))
         set)))

(defn- ext-of
  "Longest match first, so .cljrs is never read as .cljr."
  [filename]
  (some #(when (str/ends-with? filename %) %)
        (sort-by (comp - count) ext/clojure-syntax-exts)))

;;; ---------------------------------------------------------------------------
;;; The corpus and the registry agree, in both directions
;;; ---------------------------------------------------------------------------

(deftest the-corpus-covers-exactly-the-registered-dialects
  (let [files (corpus-files)]
    (testing "the corpus exists at all, since an empty walk would make every
              difference below vacuously empty"
      (is (seq files)
          (str "no files under " (.getPath corpus-dir)
               ", run the suite from the hive-carto repo root")))
    (let [covered (set (keep ext-of files))
          missing (set/difference ext/clojure-syntax-exts covered)
          extra   (set/difference covered ext/clojure-syntax-exts)]
      (testing "every registered Clojure-syntax dialect has a corpus file"
        (is (empty? missing)
            (str "registered but absent from the corpus: " (pr-str missing))))
      (testing "the corpus holds no extension the registry does not own"
        (is (empty? extra)
            (str "in the corpus but unregistered: " (pr-str extra)))))))

;;; ---------------------------------------------------------------------------
;;; Each corpus file reaches a tier, which is the property the gap violated
;;; ---------------------------------------------------------------------------

(deftest every-corpus-file-is-claimed-by-exactly-one-discovery-tier
  ;; The defect was never that a tier answered wrongly. Each declined
  ;; correctly and NOBODY claimed .cljd, so the property worth asserting is
  ;; coverage of the partition, per real file.
  (doseq [f (sort (corpus-files))
          :let [path      (.getAbsolutePath (io/file corpus-dir f))
                e         (ext-of f)
                analyzer? (contains? ext/lsp-source-exts e)
                fs-walk?  (contains? ext/fs-walked-source-exts e)]]
    (testing f
      (testing "claimed by exactly one half of the scan partition"
        (is (not= analyzer? fs-walk?)
            (str e " is claimed by " (if analyzer? "both" "neither")
                 " halves, and neither means indexed by nothing")))
      (if analyzer?
        (do
          (testing "the analyzer-ingest gate admits it"
            (is (true? (kondo-data/clj-file? path))))
          (testing "the LSP-miss backstop admits it"
            (is (= {path (str "ns-of-" path)}
                   (discovery/discover-missed-clj
                    {:candidates       [path]
                     :existing-file-ns {}
                     :exists-fn        (constantly true)
                     :clj-ns-fn        (fn [x] (str "ns-of-" x))})))))
        (testing "the analyzer gate declines it, leaving it to the fs-walk tier"
          (is (false? (kondo-data/clj-file? path))))))))

;;; ---------------------------------------------------------------------------
;;; Namespace derivation over every corpus extension
;;; ---------------------------------------------------------------------------

(deftest namespace-derivation-handles-every-corpus-extension
  ;; A `#"\.clj[cs]?$"` strip leaves the extension glued on for seven of ten
  ;; dialects, yielding a well-formed namespace symbol that names nothing.
  ;; Nothing throws, so only an assertion over the whole set catches it.
  ;;
  ;; Both of carto's own path-to-namespace derivations are exercised here,
  ;; against the real corpus filenames, so neither can drift back alone.
  (doseq [f (sort (corpus-files))
          :let [e        (ext-of f)
                stem     (subs f 0 (- (count f) (count e)))
                expected (str "conformance." (str/replace stem "_" "-"))]]
    (testing f
      (testing "bridges/file-path->ns-name"
        (is (= expected
               (bridges/file-path->ns-name (str "/x/src/conformance/" f)))))
      (testing "propagation.common/derive-ns-from-file-path"
        (is (= expected
               (pcommon/derive-ns-from-file-path (str "/x/src/conformance/" f))))))))
