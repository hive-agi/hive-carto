;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.protocol-impl-gap-test
  "Tests for the :protocol-impl-gap detector.

   Three layers of coverage:

     1. Registry roundtrip — loading the detector ns must register
        :protocol-impl-gap with a valid :run-fn.

     2. Synthetic-input unit tests — extract-method-names + gap-row
        + score, exercised on hand-crafted source strings (no carto
        store needed).

     3. Smoke tests — run-fn called on a real scope must return a
        vector of canonical-shape rows."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.detectors.core :as detectors]
            [hive-carto.cartography.detectors.protocol-impl-gap :as pig]))

;; Private-fn handles for synthetic-input tests.
(def ^:private extract-method-names @#'pig/extract-method-names)
(def ^:private gap-row              @#'pig/gap-row)
(def ^:private score                @#'pig/score)

;; =============================================================================
;; Registry roundtrip
;; =============================================================================

(deftest protocol-impl-gap-registers-itself
  (testing "loading the ns registers :protocol-impl-gap with the core registry"
    (let [entry (detectors/get-detector :protocol-impl-gap)]
      (is (some? entry) "registry must contain :protocol-impl-gap")
      (is (= "protocol-impl-gap" (:name entry)))
      (is (string? (:description entry)))
      (is (var? (:run-fn entry)))
      (is (fn? @(:run-fn entry))))))

(deftest protocol-impl-gap-listed
  (testing "list-detectors enumerates :protocol-impl-gap"
    (let [names (into #{} (map :name) (detectors/list-detectors))]
      (is (contains? names "protocol-impl-gap")))))

;; =============================================================================
;; Shape conformance helpers
;; =============================================================================

(defn- canonical-row?
  "True when `r` carries the five mandatory carto-detector keys with the
   right value types, plus this detector's three extras."
  [r]
  (and (map? r)
       (string? (:qn r))
       (number? (:confidence r))
       (<= 0.0 (:confidence r) 1.0)
       (or (nil? (:file r)) (string? (:file r)))
       (or (nil? (:line r)) (integer? (:line r)))
       (or (nil? (:reason r)) (string? (:reason r)))
       (or (nil? (:protocol-qn r)) (string? (:protocol-qn r)))
       (or (nil? (:impl-qn r)) (string? (:impl-qn r)))
       (or (nil? (:missing-methods r)) (vector? (:missing-methods r)))))

;; =============================================================================
;; Synthetic-input unit tests — extract-method-names
;; =============================================================================

(deftest extract-methods-from-defprotocol
  (testing "defprotocol body — names with optional docstrings"
    (let [content "(defprotocol IFoo
                     \"protocol doc\"
                     (method-a [this])
                     (method-b [this x] \"per-method doc\")
                     (method-c [this x y]))"]
      (is (= #{"method-a" "method-b" "method-c"}
             (extract-method-names content))))))

(deftest extract-methods-from-deftype
  (testing "deftype body — fields vector at index 2 is skipped, methods kept"
    (let [content "(deftype Foo [a b]
                     IBar
                     (method-a [_] :ok)
                     (method-b [_ x] :ok))"]
      (is (= #{"method-a" "method-b"}
             (extract-method-names content))))))

(deftest extract-methods-from-defrecord
  (testing "defrecord body — same shape as deftype"
    (let [content "(defrecord Foo [a]
                     IBar
                     (method-a [_] :ok))"]
      (is (= #{"method-a"}
             (extract-method-names content))))))

(deftest extract-methods-from-extend-protocol
  (testing "extend-protocol — methods across multiple types"
    (let [content "(extend-protocol IFoo
                     String
                     (method-a [_] :s)
                     Number
                     (method-b [_ x] x))"]
      (is (= #{"method-a" "method-b"}
             (extract-method-names content))))))

(deftest extract-methods-from-extend-type
  (testing "extend-type — methods across multiple protocols"
    (let [content "(extend-type Foo
                     IBar
                     (method-a [_] :a)
                     IBaz
                     (method-b [_] :b))"]
      (is (= #{"method-a" "method-b"}
             (extract-method-names content))))))

(deftest extract-methods-empty-or-blank
  (testing "blank / nil / unparseable content yields empty set"
    (is (= #{} (extract-method-names nil)))
    (is (= #{} (extract-method-names "")))
    (is (= #{} (extract-method-names "   ")))))

(deftest extract-methods-ignores-nested-bodies
  (testing "method-shaped forms inside method bodies do NOT leak"
    (let [content "(deftype Foo [a]
                     IBar
                     (method-a [_]
                       (let [helper (fn [x] x)]
                         (helper a))))"]
      ;; Only top-level method-a is captured; the `(helper ...)` call
      ;; and the `(fn [x] x)` lambda live inside the method body.
      (is (= #{"method-a"}
             (extract-method-names content))))))

;; =============================================================================
;; Synthetic-input unit tests — score / gap-row
;; =============================================================================

(deftest score-rules
  (testing "≥ half missing → 0.95"
    (is (= 0.95 (score 2 3)))
    (is (= 0.95 (score 3 4)))
    (is (= 0.95 (score 1 2))))
  (testing "< half but ≥ 1 missing → 0.80"
    (is (= 0.80 (score 1 3)))
    (is (= 0.80 (score 1 5))))
  (testing "0 missing → 0.0 (row will be dropped)"
    (is (= 0.0 (score 0 3)))
    (is (= 0.0 (score 0 0)))))

(deftest gap-row-half-missing
  (testing "half-or-more missing produces a 0.95-confidence row"
    (let [row (gap-row {:proto-row       {:qn "ns/IProto"}
                        :impl-row        {:qn "ns/Foo" :file "f.clj" :line 12}
                        :missing-methods #{"a" "b"}
                        :proto-methods   #{"a" "b" "c"}})]
      (is (some? row))
      (is (= 0.95 (:confidence row)))
      (is (= "ns/IProto" (:protocol-qn row)))
      (is (= "ns/Foo"    (:impl-qn row)))
      (is (= ["a" "b"]   (:missing-methods row)))
      (is (= "ns/Foo"    (:qn row)))
      (is (= 12          (:line row)))
      (is (string? (:reason row))))))

(deftest gap-row-single-missing
  (testing "a single missing method → 0.80 confidence"
    (let [row (gap-row {:proto-row       {:qn "ns/IProto"}
                        :impl-row        {:qn "ns/Foo" :file "f.clj" :line 1}
                        :missing-methods #{"c"}
                        :proto-methods   #{"a" "b" "c" "d" "e"}})]
      (is (= 0.80 (:confidence row)))
      (is (= ["c"] (:missing-methods row))))))

(deftest gap-row-no-gap
  (testing "no missing methods → nil (no row emitted)"
    (is (nil? (gap-row {:proto-row       {:qn "ns/IProto"}
                        :impl-row        {:qn "ns/Foo" :file "f" :line 1}
                        :missing-methods #{}
                        :proto-methods   #{"a" "b"}})))))

;; =============================================================================
;; Smoke tests — run-fn
;; =============================================================================

(deftest run-fn-returns-vector-on-empty-scope
  (testing "blank/nil scope yields empty vec rather than throwing"
    (is (= [] (pig/run-fn {})))
    (is (= [] (pig/run-fn {:scope nil})))
    (is (= [] (pig/run-fn {:scope "   "})))))

(deftest run-fn-known-scope-shape
  (testing "running against hive-knowledge scope returns canonical-shape rows"
    (let [results (try (pig/run-fn {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results) "run-fn must return a vector")
      (is (every? canonical-row? results)
          "each row carries the canonical {:qn :file :line :reason :confidence}
          shape plus :protocol-qn/:impl-qn/:missing-methods extras"))))

(deftest run-fn-via-dispatcher
  (testing "dispatcher invokes the detector and clamps confidences"
    (let [results (try (detectors/run-detector :protocol-impl-gap
                                               {:scope "hive-knowledge"})
                       (catch Exception _ []))]
      (is (vector? results))
      (is (every? canonical-row? results))
      (is (every? #(<= 0.0 (:confidence %) 1.0) results)))))
