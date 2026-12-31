;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.extract-tag-test
  "Contract for the ONE definition of `extract-tag` and every re-export of it.

   `scan.tags/extract-tag` is the single source. Six namespaces re-export it and
   one aliases the var. The contract is that all of them answer identically on
   every input, including a tag sequence holding nil, symbols or keywords.

   The re-export inventory is DERIVED from the loaded namespaces rather than
   transcribed, so a seventh copy cannot appear without this namespace failing."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.artisan.carto.apply.interceptors]
            [hive-carto.artisan.carto.apply.propagation.common :as prop-common]
            [hive-carto.artisan.carto.read.resolve :as rsv]
            [hive-carto.carto-editing.bridges :as bridges]
            [hive-carto.carto-editing.read-file :as read-file]
            [hive-carto.carto-editing.update-callers]
            [hive-carto.cartography.query]
            [hive-carto.cartography.scan.tags :as tags]))

(def ^:private canonical tags/extract-tag)

(defn- private-fn
  "Deref a var by symbol, so a private re-export is reachable."
  [sym]
  (deref (requiring-resolve sym)))

(def ^:private re-exports
  "{namespace-name callable} for every re-export of the canonical fn."
  {"hive-carto.carto-editing.bridges"                  bridges/extract-tag
   "hive-carto.carto-editing.read-file"                read-file/extract-tag
   "hive-carto.artisan.carto.read.resolve"             rsv/extract-tag
   "hive-carto.artisan.carto.apply.propagation.common" prop-common/extract-tag
   "hive-carto.cartography.query"
   (private-fn 'hive-carto.cartography.query/extract-tag)
   "hive-carto.carto-editing.update-callers"
   (private-fn 'hive-carto.carto-editing.update-callers/extract-tag)
   "hive-carto.artisan.carto.apply.interceptors"
   (private-fn 'hive-carto.artisan.carto.apply.interceptors/extract-tag)})

;; ---------------------------------------------------------------------------
;; The pre-fix implementation, kept verbatim as the MUTANT. Every property below
;; must be able to tell it apart from the canonical one.
;; ---------------------------------------------------------------------------

(defn- unguarded
  [prefix tags]
  (some #(when (str/starts-with? % prefix) (subs % (count prefix))) tags))

;; ---------------------------------------------------------------------------
;; Example / golden
;; ---------------------------------------------------------------------------

(deftest the-ordinary-path
  (is (= "acme.core" (canonical "ns:" ["carto" "ns:acme.core" "qn:acme.core/f"])))
  (is (= "acme.core/f" (canonical "qn:" ["carto" "ns:acme.core" "qn:acme.core/f"])))
  (is (nil? (canonical "file:" ["carto" "ns:acme.core"]))))

(deftest the-first-match-wins
  (is (= "a" (canonical "ns:" ["ns:a" "ns:b"]))))

(deftest an-empty-prefix-match-yields-the-empty-string-not-nil
  (testing "the tag is present and carries no value - distinct from absent"
    (is (= "" (canonical "ns:" ["ns:"])))))

(deftest totality-over-a-ragged-tag-sequence
  (testing "nil, symbols, keywords and numbers are SKIPPED, never coerced"
    (is (= "a/b" (canonical "qn:" [nil "qn:a/b"])))
    (is (nil? (canonical "qn:" ['qn:a/b])))
    (is (= "a/b" (canonical "qn:" [:kw 42 nil 'sym "qn:a/b"])))
    (is (nil? (canonical "qn:" nil)))
    (is (nil? (canonical "qn:" [])))))

(deftest the-pre-fix-implementation-really-was-different
  (testing "a nil element - the case most likely to occur in a real tag vector"
    (is (thrown? NullPointerException (unguarded "qn:" [nil "qn:a/b"])))
    (is (= "a/b" (canonical "qn:" [nil "qn:a/b"]))))
  (testing "a symbol whose toString starts with the prefix"
    (is (thrown? ClassCastException (unguarded "qn:" ['qn:a/b])))
    (is (nil? (canonical "qn:" ['qn:a/b]))))
  (testing "so the two are NOT interchangeable, which is why there is one of them"
    (is (not= (try (unguarded "qn:" [nil "qn:a/b"]) (catch Throwable _ ::threw))
              (canonical "qn:" [nil "qn:a/b"])))))

;; ---------------------------------------------------------------------------
;; Property
;; ---------------------------------------------------------------------------

(def ^:private gen-prefix (gen/elements ["qn:" "ns:" "file:" "form:" "vis:"]))

(def ^:private gen-tag-element
  (gen/one-of
   [(gen/fmap #(str "qn:" %) gen/string-alphanumeric)
    (gen/fmap #(str "ns:" %) gen/string-alphanumeric)
    (gen/fmap #(str "vis:" %) gen/string-alphanumeric)
    gen/string-alphanumeric
    (gen/return nil)
    (gen/elements [:kw :qn:looks-like-one 'sym 'qn:a/b 42 3.5])]))

(def ^:private gen-tags (gen/vector gen-tag-element 0 12))

(defspec every-re-export-agrees-with-the-canonical-definition 300
  (prop/for-all [prefix gen-prefix tags gen-tags]
    (let [expected (canonical prefix tags)]
      (every? (fn [[_ f]] (= expected (f prefix tags))) re-exports))))

(defspec the-canonical-definition-is-total 300
  (prop/for-all [prefix gen-prefix tags gen-tags]
    (let [v (canonical prefix tags)]
      (or (nil? v) (string? v)))))

(defspec a-hit-reconstructs-an-element-that-was-actually-present 300
  (prop/for-all [prefix gen-prefix tags gen-tags]
    (if-let [v (canonical prefix tags)]
      (contains? (set tags) (str prefix v))
      true)))

(defspec only-a-string-element-can-ever-match 300
  (prop/for-all [prefix gen-prefix tags gen-tags]
    (= (canonical prefix tags)
       (canonical prefix (filter string? tags)))))

;; ---------------------------------------------------------------------------
;; Non-vacuity controls
;; ---------------------------------------------------------------------------

(deftest the-generator-actually-produces-discriminating-inputs
  (testing "without this, every property above could pass vacuously"
    (let [samples (gen/sample gen-tags 200)
          differs (filter (fn [tags]
                            (not= (try (unguarded "qn:" tags) (catch Throwable _ ::threw))
                                  (canonical "qn:" tags)))
                          samples)]
      (is (pos? (count differs))
          "the generator must produce tag sequences on which the pre-fix
           implementation and the canonical one disagree - otherwise
           every-re-export-agrees-with-the-canonical-definition proves nothing"))))

(deftest the-agreement-property-rejects-the-pre-fix-implementation
  (testing "POSITIVE - the real re-exports satisfy it"
    (is (every? (fn [[_ f]] (= (canonical "qn:" [nil "qn:a/b"]) (f "qn:" [nil "qn:a/b"])))
                re-exports)))
  (testing "NEGATIVE - the mutant does not"
    (is (not= (canonical "qn:" [nil "qn:a/b"])
              (try (unguarded "qn:" [nil "qn:a/b"]) (catch Throwable _ ::threw))))))

;; ---------------------------------------------------------------------------
;; OCP closure - the inventory is derived, so a 7th copy cannot appear quietly
;; ---------------------------------------------------------------------------

(deftest no-namespace-defines-its-own-extract-tag
  (testing "every hive-carto var named extract-tag must be a re-export declared
            above; a new private copy fails here rather than drifting silently"
    (let [found (into (sorted-set)
                      (for [n    (all-ns)
                            :let [nm (str (ns-name n))]
                            :when (str/starts-with? nm "hive-carto.")
                            [s _] (ns-interns n)
                            :when (= 'extract-tag s)]
                        nm))
          declared (into (sorted-set) (keys re-exports))]
      (is (= declared (into (sorted-set) (remove #{"hive-carto.cartography.scan.tags"} found)))
          (str "undeclared extract-tag definitions: "
               (pr-str (remove (conj declared "hive-carto.cartography.scan.tags") found)))))))

(deftest every-declared-re-export-resolves-to-a-callable
  (testing "guards against an exemption naming a var that no longer exists"
    (doseq [[nm f] re-exports]
      (is (ifn? f) (str nm " is not callable")))))
