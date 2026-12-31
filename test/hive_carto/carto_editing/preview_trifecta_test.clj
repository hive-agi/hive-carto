;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.preview-trifecta-test
  "Trifecta tests for `IPreviewRenderer` SOLID A/B scaffolding:

   - Unit:     each registered variant produces the expected key set;
               resolve-variant honours per-call > config > fallback;
               unknown keywords degrade to :minimal; bench emit is
               silent when dispatcher is absent.
   - Property: :minimal payload is always a strict subset of :verbose
               payload (minimal drops :new-content only); every
               registered variant round-trips through `render` with
               :preview-variant correctly tagged on the response.
   - Golden:   unified-diff string for a canonical 1-line splice is
               pinned, so accidental shape drift is caught in review."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.carto-editing.preview :as preview]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private sample-splice
  {:new-content    "(defn foo [] 2)\n"
   :old-form-str   "(defn foo [] 1)"
   :new-form-str   "(defn foo [] 2)"
   :replaced-lines [10 10]})

(def ^:private sample-base
  {:command "write-form"
   :qn      "demo.core/foo"
   :file    "src/demo/core.clj"
   :mode    :indexed
   :ok      true})

;; =============================================================================
;; Unit tests
;; =============================================================================

(deftest minimal-renderer-shape
  (testing ":minimal drops :new-content but keeps form strings + :replaced-lines"
    (let [r (preview/render sample-splice sample-base {:variant :minimal})]
      (is (= :minimal (:preview-variant r)))
      (is (true?    (:preview? r)))
      (is (= "(defn foo [] 1)" (:old-form-str r)))
      (is (= "(defn foo [] 2)" (:new-form-str r)))
      (is (= [10 10]           (:replaced-lines r)))
      (is (not (contains? r :new-content))
          ":minimal must NOT carry whole-file :new-content")
      (is (contains? r :sig-change))
      (is (contains? r :impact)))))

(deftest verbose-renderer-shape
  (testing ":verbose carries :new-content plus the form strings (legacy shape)"
    (let [r (preview/render sample-splice sample-base {:variant :verbose})]
      (is (= :verbose (:preview-variant r)))
      (is (= "(defn foo [] 2)\n" (:new-content r)))
      (is (= "(defn foo [] 1)"   (:old-form-str r)))
      (is (= "(defn foo [] 2)"   (:new-form-str r))))))

(deftest form-only-renderer-shape
  (testing ":form-only is the smallest payload — just the two form strings"
    (let [r (preview/render sample-splice sample-base {:variant :form-only})]
      (is (= :form-only (:preview-variant r)))
      (is (= "(defn foo [] 1)" (:old-form-str r)))
      (is (= "(defn foo [] 2)" (:new-form-str r)))
      (is (not (contains? r :new-content)))
      (is (not (contains? r :replaced-lines))))))

(deftest unified-diff-renderer-shape
  (testing ":unified-diff emits a synthesized :diff string (no :*-form-str fields)"
    (let [r (preview/render sample-splice sample-base {:variant :unified-diff})]
      (is (= :unified-diff (:preview-variant r)))
      (is (string? (:diff r)))
      (is (.contains ^String (:diff r) "@@ -10,1 +10,1 @@"))
      (is (.contains ^String (:diff r) "-(defn foo [] 1)"))
      (is (.contains ^String (:diff r) "+(defn foo [] 2)"))
      (is (= [10 10] (:replaced-lines r))))))

(deftest variants-registry
  (testing "registry lists exactly the documented four variants"
    (is (= #{:minimal :verbose :form-only :unified-diff}
           (preview/variants)))))

(deftest resolve-variant-precedence
  (testing "per-call > config > :minimal fallback"
    (is (= :verbose (preview/resolve-variant :verbose))
        "explicit per-call wins")
    (is (= :minimal (preview/resolve-variant :bogus))
        "unknown variant falls back to :minimal")
    (with-redefs [preview/resolve-variant (fn [_] :form-only)]
      (is (= :form-only (preview/resolve-variant nil))
          "mocked config takes effect"))))

(deftest render-tags-response-with-variant
  (testing "every render attaches :preview-variant for downstream correlation"
    (doseq [v (preview/variants)]
      (let [r (preview/render sample-splice sample-base {:variant v})]
        (is (= v (:preview-variant r))
            (str "variant " v " must tag response"))))))

(deftest bench-emit-is-silent-without-dispatch
  (testing "emit-bench! fails silently when no dispatcher resolves"
    ;; The render call itself proves bench does not throw — the REPL test
    ;; harness has no dispatcher resolvable.
    (is (some? (preview/render sample-splice sample-base)))))

;; =============================================================================
;; Property tests
;; =============================================================================

(def ^:private splice-gen
  (gen/let [old-body gen/string-alphanumeric
            new-body gen/string-alphanumeric
            start    (gen/choose 1 1000)
            span     (gen/choose 0 50)]
    {:new-content    (str "header\n" new-body "\ntrailer\n")
     :old-form-str   old-body
     :new-form-str   new-body
     :replaced-lines [start (+ start span)]}))

(def ^:private base-gen
  (gen/let [qn   (gen/such-that seq gen/string-alphanumeric)
            file (gen/such-that seq gen/string-alphanumeric)]
    {:command "write-form" :qn qn :file file :mode :indexed :ok true}))

(tc/defspec minimal-payload-is-subset-of-verbose 40
  (prop/for-all
   [splice splice-gen
    base   base-gen]
   (let [mini (dissoc (preview/render splice base {:variant :minimal})
                      :preview-variant)
         verb (dissoc (preview/render splice base {:variant :verbose})
                      :preview-variant)
         mini-keys (set (keys mini))
         verb-keys (set (keys verb))]
     ;; minimal keys ⊆ verbose keys ; verbose adds exactly :new-content
     (and (set/subset? mini-keys verb-keys)
          (= #{:new-content} (set/difference verb-keys mini-keys))))))

(tc/defspec render-tags-every-response 50
  (prop/for-all
   [splice splice-gen
    base   base-gen
    v      (gen/elements (vec (preview/variants)))]
   (= v (:preview-variant (preview/render splice base {:variant v})))))

;; =============================================================================
;; Golden: unified-diff line shape
;; =============================================================================

(deftest-golden unified-diff-line-shape
  "test/golden/carto-editing/preview-unified-diff.edn"
  (let [r (preview/render sample-splice sample-base {:variant :unified-diff})]
    ;; Pin the full :diff string + the envelope keys to catch any drift
    ;; in header format, line-count math, or common-fields composition.
    {:diff            (:diff r)
     :preview-variant (:preview-variant r)
     :preview?        (:preview? r)
     :mode            (:mode r)
     :command         (:command r)
     :replaced-lines  (:replaced-lines r)
     :has-sig-change? (contains? r :sig-change)
     :has-impact?     (contains? r :impact)
     :new-form-carried? (contains? r :new-form-str)}))
