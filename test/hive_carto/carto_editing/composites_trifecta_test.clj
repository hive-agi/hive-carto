;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.composites-trifecta-test
  "Trifecta tests (unit + property + golden) for the extract-namespace
   composite builder.

   Covers:
   - extract-namespace with valid/invalid inputs
   - Patch structure: create-file, delete-form, insert-form, add-require, alias-def
   - Visibility modes (:public → defn, :private → defn-)
   - Alias modes (:def-private, :none)
   - Helper functions in isolation (ns->file-path, derive-alias,
     publicize-form, extract-ns-refs)

   Property tests verify:
   - patch-count >= (count source-qns)
   - Every source qn appears in exactly one :patch/delete-form
   - Every source qn appears in exactly one :patch/insert-form (by content)

   Golden test locks down a known 2-form extraction."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.carto-editing.composites :as composites]
            [hive-carto.carto-editing.patch :as patch]))

;; =============================================================================
;; Test source fixture
;; =============================================================================

(def ^:private test-source
  "(ns test.ns\n  (:require [clojure.string :as str]))\n\n(defn- foo\n  \"A foo fn.\"\n  [x]\n  (str/upper-case x))\n\n(defn- bar\n  [x y]\n  (+ x y))\n\n(defn public-fn\n  [x]\n  (foo (bar x 1)))\n")

(def ^:private ^:dynamic *temp-dir* nil)
(def ^:private ^:dynamic *source-file* nil)

(defn- setup-temp-fixture [f]
  (let [dir  (java.io.File/createTempFile "composites-test" "")
        _    (.delete dir)
        _    (.mkdirs dir)
        file (io/file dir "test" "ns.clj")]
    (.mkdirs (.getParentFile file))
    (spit file test-source)
    (try
      (binding [*temp-dir*   (.getAbsolutePath dir)
                *source-file* (.getAbsolutePath file)]
        (f))
      (finally
        ;; cleanup
        (doseq [f (reverse (file-seq dir))]
          (.delete f))))))

(use-fixtures :each setup-temp-fixture)

;; =============================================================================
;; Helper: build extraction opts for tests
;; =============================================================================

(defn- extract-opts
  "Build extraction opts pointing at the temp source file."
  ([]
   (extract-opts {}))
  ([overrides]
   (merge {:source-qns  ["test.ns/foo" "test.ns/bar"]
           :target-ns   "test.ns.extracted"
           :target-file (str *temp-dir* "/test/ns/extracted.clj")
           :source-file *source-file*
           :visibility  :public
           :alias-mode  :def-private
           :scope       "test-project"}
          overrides)))

;; =============================================================================
;; Unit: extract-namespace returns CartoPatch
;; =============================================================================

(deftest extract-namespace-returns-patch
  (testing "valid qns returns CartoPatch (not error map)"
    (let [result (composites/extract-namespace (extract-opts))]
      (is (not (contains? result :error))
          "should not be an error map")
      (is (some? (:adt/variant result))
          "should be a CartoPatch ADT value"))))

;; =============================================================================
;; Unit: result contains :patch/create-file for target
;; =============================================================================

(deftest patch-contains-create-file
  (testing "result patch contains :patch/create-file for target file"
    (let [result (composites/extract-namespace (extract-opts))
          ops    (patch/flatten-patch result)
          creates (filter #(= :patch/create-file (:adt/variant %)) ops)]
      (is (= 1 (count creates))
          "exactly one create-file op")
      (is (= (str *temp-dir* "/test/ns/extracted.clj")
             (:file (first creates)))
          "create-file targets the specified file"))))

;; =============================================================================
;; Unit: result contains :patch/delete-form for each source qn
;; =============================================================================

(deftest patch-contains-delete-forms
  (testing "result patch contains :patch/delete-form for each source qn"
    (let [result  (composites/extract-namespace (extract-opts))
          ops     (patch/flatten-patch result)
          deletes (filter #(= :patch/delete-form (:adt/variant %)) ops)
          del-qns (set (map :qn deletes))]
      (is (= #{"test.ns/foo" "test.ns/bar"} del-qns)
          "one delete per source qn"))))

;; =============================================================================
;; Unit: result contains :patch/insert-form for each form into target
;; =============================================================================

(deftest patch-contains-insert-forms
  (testing "result patch contains :patch/insert-form for each form into target"
    (let [result  (composites/extract-namespace (extract-opts))
          ops     (patch/flatten-patch result)
          inserts (filter #(= :patch/insert-form (:adt/variant %)) ops)
          files   (set (map :file inserts))]
      (is (= 2 (count inserts))
          "one insert per source qn")
      (is (every? #(= (str *temp-dir* "/test/ns/extracted.clj") %)
                  files)
          "all inserts target the extracted file"))))

;; =============================================================================
;; Unit: result contains :patch/add-require on source file
;; =============================================================================

(deftest patch-contains-add-require
  (testing "result patch contains :patch/add-require on source file"
    (let [result (composites/extract-namespace (extract-opts))
          ops    (patch/flatten-patch result)
          reqs   (filter #(= :patch/add-require (:adt/variant %)) ops)]
      (is (>= (count reqs) 1)
          "at least one add-require op")
      (is (some #(= *source-file* (:file %)) reqs)
          "add-require targets the source file")
      (is (some #(= "test.ns.extracted" (:ns %)) reqs)
          "adds require for the target namespace"))))

;; =============================================================================
;; Unit: alias-mode :def-private produces alias-def ops
;; =============================================================================

(deftest alias-mode-def-private
  (testing "when alias-mode is :def-private, result contains :patch/alias-def for each form"
    (let [result   (composites/extract-namespace
                     (extract-opts {:alias-mode :def-private}))
          ops      (patch/flatten-patch result)
          aliases  (filter #(= :patch/alias-def (:adt/variant %)) ops)
          a-names  (set (map :name aliases))]
      (is (= 2 (count aliases))
          "one alias per extracted form")
      (is (= #{"foo" "bar"} a-names)
          "alias names match extracted form names"))))

;; =============================================================================
;; Unit: alias-mode :none produces no alias-def ops
;; =============================================================================

(deftest alias-mode-none
  (testing "when alias-mode is :none, no alias-def ops"
    (let [result  (composites/extract-namespace
                    (extract-opts {:alias-mode :none}))
          ops     (patch/flatten-patch result)
          aliases (filter #(= :patch/alias-def (:adt/variant %)) ops)]
      (is (zero? (count aliases))
          "no alias-def ops when alias-mode is :none"))))

;; =============================================================================
;; Unit: visibility :public → defn (not defn-)
;; =============================================================================

(deftest visibility-public-uses-defn
  (testing "when visibility is :public, inserted form text has defn not defn-"
    (let [result  (composites/extract-namespace
                    (extract-opts {:visibility :public}))
          ops     (patch/flatten-patch result)
          inserts (filter #(= :patch/insert-form (:adt/variant %)) ops)
          bodies  (map :body inserts)]
      (is (every? #(str/includes? % "(defn ") bodies)
          "all inserted forms use defn (public)")
      (is (not-any? #(str/includes? % "(defn- ") bodies)
          "no inserted forms use defn- when visibility is :public"))))

;; =============================================================================
;; Unit: empty source-qns returns error
;; =============================================================================

(deftest empty-source-qns-error
  (testing "empty source-qns returns error"
    (let [result (composites/extract-namespace
                   (extract-opts {:source-qns []}))]
      (is (contains? result :error)
          "empty source-qns produces error map"))))

;; =============================================================================
;; Unit: invalid qn (can't resolve) returns error
;; =============================================================================

(deftest invalid-qn-error
  (testing "invalid qn that can't be resolved returns error"
    (let [result (composites/extract-namespace
                   (extract-opts {:source-qns ["nonexistent.ns/ghost"]}))]
      (is (contains? result :error)
          "unresolvable qn produces error map"))))

;; =============================================================================
;; Property tests — generators
;; =============================================================================

(def ^:private gen-form-name
  (gen/elements ["foo" "bar" "baz" "qux" "helper" "process"]))

(def ^:private gen-qns
  (gen/fmap (fn [names]
              (mapv #(str "test.ns/" %) (distinct names)))
            (gen/not-empty (gen/vector gen-form-name 1 4))))

;; ---------------------------------------------------------------------------
;; Invariant A: patch-count >= (count source-qns)
;;   At least one op per extracted qualified name.
;; ---------------------------------------------------------------------------

(tc/defspec patch-count-gte-source-qns 20
  (prop/for-all [qns gen-qns]
    ;; Filter to qns that actually exist in the source
    (let [valid-qns (filterv #(contains? #{"test.ns/foo" "test.ns/bar"} %) qns)]
      (if (empty? valid-qns)
        true ;; trivially true for no valid qns
        (let [result (composites/extract-namespace
                       (merge (extract-opts) {:source-qns valid-qns}))]
          (if (contains? result :error)
            true ;; errors are allowed, skip
            (>= (patch/patch-count result) (count valid-qns))))))))

;; ---------------------------------------------------------------------------
;; Invariant B: every source qn appears in exactly one :patch/delete-form
;; ---------------------------------------------------------------------------

(tc/defspec every-qn-has-one-delete 20
  (prop/for-all [qns gen-qns]
    (let [valid-qns (filterv #(contains? #{"test.ns/foo" "test.ns/bar"} %) qns)
          valid-qns (vec (distinct valid-qns))]
      (if (empty? valid-qns)
        true
        (let [result (composites/extract-namespace
                       (merge (extract-opts) {:source-qns valid-qns}))]
          (if (contains? result :error)
            true
            (let [ops     (patch/flatten-patch result)
                  deletes (filter #(= :patch/delete-form (:adt/variant %)) ops)
                  del-qns (map :qn deletes)]
              (and (= (count valid-qns) (count deletes))
                   (= (set valid-qns) (set del-qns))))))))))

;; ---------------------------------------------------------------------------
;; Invariant C: every source qn appears in exactly one :patch/insert-form
;; ---------------------------------------------------------------------------

(tc/defspec every-qn-has-one-insert 20
  (prop/for-all [qns gen-qns]
    (let [valid-qns (filterv #(contains? #{"test.ns/foo" "test.ns/bar"} %) qns)
          valid-qns (vec (distinct valid-qns))]
      (if (empty? valid-qns)
        true
        (let [result (composites/extract-namespace
                       (merge (extract-opts) {:source-qns valid-qns}))]
          (if (contains? result :error)
            true
            (let [ops     (patch/flatten-patch result)
                  inserts (filter #(= :patch/insert-form (:adt/variant %)) ops)]
              (= (count valid-qns) (count inserts)))))))))

;; =============================================================================
;; Property tests — extract-ns-refs hardening (nil-safe + shape)
;; =============================================================================

;; ---------------------------------------------------------------------------
;; Invariant D: extract-ns-refs never throws for ANY string (or nil).
;;   Regression guard for the pre-guard NPE bug: `re-seq` on nil would throw
;;   before the `(if (str/blank? form-text) #{} ...)` nil-guard was added.
;; ---------------------------------------------------------------------------

(tc/defspec extract-ns-refs-never-throws 100
  (prop/for-all [s (gen/one-of [(gen/return nil) gen/string gen/string-ascii])]
    (do (composites/extract-ns-refs s)
        true)))

;; ---------------------------------------------------------------------------
;; Invariant E: result is always a set (possibly empty) — count non-negative.
;; ---------------------------------------------------------------------------

(tc/defspec extract-ns-refs-returns-set 100
  (prop/for-all [s (gen/one-of [(gen/return nil) gen/string gen/string-ascii])]
    (let [r (composites/extract-ns-refs s)]
      (and (set? r)
           (nat-int? (count r))))))

;; ---------------------------------------------------------------------------
;; Invariant F: every element is a non-blank string matching the prefix shape
;;   — identifier-starts-with-letter, no slash, not in the noise set.
;; ---------------------------------------------------------------------------

(tc/defspec extract-ns-refs-element-shape 100
  (prop/for-all [s (gen/one-of [(gen/return nil) gen/string gen/string-ascii])]
    (let [r (composites/extract-ns-refs s)]
      (every? (fn [x]
                (and (string? x)
                     (not (str/blank? x))
                     (not (str/includes? x "/"))
                     (not (contains? #{"clojure.core" "clj" "cljs"} x))
                     (re-matches #"[a-zA-Z][a-zA-Z0-9.*_-]*" x)))
              r))))

;; =============================================================================
;; Golden test: known 2-form extraction
;; =============================================================================

(def ^:private golden-extract-opts
  {:source-qns  ["test.ns/foo" "test.ns/bar"]
   :target-ns   "test.ns.extracted"
   :target-file "/tmp/composites-golden/test/ns/extracted.clj"
   :source-file nil  ;; replaced at test time
   :visibility  :public
   :alias-mode  :def-private
   :scope       "test-project"})

(deftest-golden extract-namespace-2-form
  "test/golden/carto-editing/composites-extract-2-form.edn"
  (let [opts   (assoc golden-extract-opts :source-file *source-file*)
        result (composites/extract-namespace opts)
        ops    (patch/flatten-patch result)]
    {:patch-count   (patch/patch-count result)
     :op-variants   (mapv :adt/variant ops)
     :summary       (dissoc (patch/patch-summary result) :files-affected)
     :delete-qns    (set (map :qn (filter #(= :patch/delete-form (:adt/variant %)) ops)))
     :insert-count  (count (filter #(= :patch/insert-form (:adt/variant %)) ops))
     :create-count  (count (filter #(= :patch/create-file (:adt/variant %)) ops))
     :require-count (count (filter #(= :patch/add-require (:adt/variant %)) ops))
     :alias-count   (count (filter #(= :patch/alias-def (:adt/variant %)) ops))
     :alias-names   (set (map :name (filter #(= :patch/alias-def (:adt/variant %)) ops)))}))
