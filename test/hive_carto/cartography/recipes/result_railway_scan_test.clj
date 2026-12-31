;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.recipes.result-railway-scan-test
  "Coverage for the `result-railway` recipe: the three ladder kinds, the
   refusals that keep it from double-reporting `try-catch-to-hive-dsl`, the
   per-arity counting rule, and the review-only contract at the apply
   pipeline's default threshold."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.recipes.apply-harness :as harness]
            [hive-carto.cartography.recipes.builtin]
            [hive-carto.cartography.recipes.core :as registry]
            [hive-carto.cartography.recipes.result-railway-scan :as rr]))

;; =============================================================================
;; Fixture namespace
;; =============================================================================

(def ^:private fixture
  "A namespace covering every path the scanner distinguishes."
  (str "(ns fixture.result-railway)\n"
       "\n"
       ";; ladder: two sibling try/catch steps in one arity\n"
       "(defn load-and-parse [path]\n"
       "  (let [raw (try (slurp path) (catch Exception _ nil))\n"
       "        doc (try (parse raw) (catch Exception _ nil))]\n"
       "    doc))\n"
       "\n"
       ";; nested: the error path has its own error path\n"
       "(defn save! [x]\n"
       "  (try (store! x)\n"
       "       (catch Exception e\n"
       "         (try (log! e) (catch Exception _ nil)))))\n"
       "\n"
       ";; nil ladder: hand-written short-circuits\n"
       "(defn price [order]\n"
       "  (let [sku (:sku order)]\n"
       "    (if (nil? sku)\n"
       "      nil\n"
       "      (let [item (lookup sku)]\n"
       "        (when-not item nil)\n"
       "        (:price item)))))\n"
       "\n"
       ";; ONE try/catch: try-catch-to-hive-dsl's subject, not a ladder\n"
       "(defn read-config [p]\n"
       "  (try (slurp p) (catch Exception _ nil)))\n"
       "\n"
       ";; two tries, but one per arity: not a ladder\n"
       "(defn fetch\n"
       "  ([k] (try (get-it k) (catch Exception _ nil)))\n"
       "  ([k d] (try (get-it k) (catch Exception _ d))))\n"
       "\n"
       ";; try/finally carries no catch: not an error ladder\n"
       "(defn with-two-closes [a b]\n"
       "  (try (use! a) (finally (close! a)))\n"
       "  (try (use! b) (finally (close! b))))\n"
       "\n"
       ";; one nil guard alone\n"
       "(defn name-of [u]\n"
       "  (when-not u nil))\n"))

(defn- hits-of [source] (rr/scan-source source))

(defn- hit-named
  "The hit whose enclosing defn is named `n`."
  [source n]
  (first (filter #(= n (:enclosing-fn %)) (hits-of source))))

(defn- kind-of [source n] (get-in (hit-named source n) [:classification :kind]))

;; =============================================================================
;; Detection
;; =============================================================================

(deftest detects-sequential-try-catch
  (testing "two sibling try/catch steps in one arity"
    (is (= :sequential-try-catch (kind-of fixture "load-and-parse")))
    (is (= 2 (get-in (hit-named fixture "load-and-parse")
                     [:classification :details :sequential-try-catch])))))

(deftest detects-a-nested-try
  (testing "a try inside a catch clause"
    (is (= :nested-try (kind-of fixture "save!")))))

(deftest detects-a-nil-check-ladder
  (testing "two nil guards in one arity, reported with their symbols"
    (let [hit (hit-named fixture "price")]
      (is (= :nil-check-ladder (kind-of fixture "price")))
      (is (= '[sku item] (get-in hit [:classification :details :nil-check-ladder])))
      (is (str/includes? (get-in hit [:suggestion :reason]) "sku item")))))

;; =============================================================================
;; Refusals
;; =============================================================================

(deftest a-single-try-catch-is-not-a-ladder
  (testing "one try/catch belongs to try-catch-to-hive-dsl; double-reporting is a defect"
    (is (nil? (hit-named fixture "read-config")))))

(deftest tries-in-different-arities-are-not-a-ladder
  (testing "counting is per arity"
    (is (nil? (hit-named fixture "fetch")))))

(deftest try-finally-is-not-an-error-ladder
  (testing "a try with no catch decides no failure"
    (is (nil? (hit-named fixture "with-two-closes")))))

(deftest a-single-nil-guard-is-not-a-ladder
  (is (nil? (hit-named fixture "name-of"))))

(deftest a-try-symbol-in-a-string-or-quoted-data-is-not-a-form
  (testing "only real forms count"
    (is (nil? (hit-named "(ns a)\n(defn f [] \"(try x (catch E _ 1)) (try y (catch E _ 2))\")\n" "f")))))

;; =============================================================================
;; Several kinds in one defn
;; =============================================================================

(deftest the-strongest-kind-names-the-hit-and-the-rest-are-listed
  (let [src (str "(ns a)\n"
                 "(defn g [a b]\n"
                 "  (try (f a) (catch Exception _ nil))\n"
                 "  (try (f b) (catch Exception _ nil))\n"
                 "  (when-not a nil)\n"
                 "  (when-not b nil))\n")
        hit (hit-named src "g")]
    (is (= :sequential-try-catch (get-in hit [:classification :kind])))
    (is (= [:sequential-try-catch :nil-check-ladder]
           (get-in hit [:classification :details :kinds])))
    (is (str/includes? (get-in hit [:suggestion :reason]) "Also found: nil-check-ladder"))))

;; =============================================================================
;; Arity parsing
;; =============================================================================

(deftest arity-bodies-skips-docstring-and-attr-map
  (is (= [['(body)]] (rr/arity-bodies '(defn f "doc" {:a 1} [x] (body)))))
  (is (= [['(one)] ['(two)]] (rr/arity-bodies '(defn f ([x] (one)) ([x y] (two)))))))

;; =============================================================================
;; Review-only contract
;; =============================================================================

(deftest every-suggestion-is-review-only
  (let [hits (hits-of fixture)]
    (is (= 3 (count hits)))
    (doseq [hit hits]
      (is (nil? (get-in hit [:suggestion :new-body])) (pr-str hit))
      (is (str/starts-with? (get-in hit [:suggestion :reason]) "result-railway:")))))

(deftest the-apply-is-a-no-op-at-any-threshold
  (is (= fixture (harness/apply-recipe-to-source :result-railway fixture)))
  (is (= fixture (harness/apply-recipe-to-source :result-railway fixture {:threshold 0.0})))
  (is (< rr/ladder-confidence 0.85)))

;; =============================================================================
;; Gates
;; =============================================================================

(deftest unparseable-or-blank-source-yields-no-hits
  (is (= [] (rr/scan-source "(defn broken [")))
  (is (= [] (rr/scan-source "")))
  (is (= [] (rr/scan-source nil))))

(deftest scan-file-reports-a-missing-path-loudly
  (is (some? (:error (rr/scan-file {}))))
  (is (some? (:error (rr/scan-file {:file "/nonexistent/nope.clj"})))))

;; =============================================================================
;; Registration
;; =============================================================================

(deftest recipe-is-registered-review-only
  (let [entry (registry/get-recipe "result-railway")]
    (is (some? entry))
    (is (fn? (:scan-fn entry)))
    (is (seq (:patterns entry)))
    (is (str/includes? (str (:description entry)) "REVIEW-ONLY"))))
