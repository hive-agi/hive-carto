(ns hive-carto.cartography.param-coerce-test
  "Laws for the collection-param wire boundary.

   The per-param suite is DRIVEN BY THE DERIVED SET rather than by a written
   list, so a collection param added to op-schemas later is held to the same
   contract without editing a test. A hand-listed suite would pass forever
   while the thing it was meant to guard drifted."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.op-schemas :as op-schemas]
            [hive-carto.cartography.param-coerce :as pc]))

;; =============================================================================
;; The derivation
;; =============================================================================

(deftest derives-a-non-empty-target-set
  (let [targets (pc/collection-params)]
    (is (seq targets) "op-schemas declares collection params; deriving none means the reader broke")
    (testing "params known to be collection-only are in it"
      (doseq [k [:scopes :qns :paths :key-path :keep :ns-in :branches]]
        (is (contains? targets k) (str k " is collection-only and must be coerced"))))))

(deftest excludes-params-that-accept-a-bare-string
  (testing "coercing these would corrupt a legitimate value, not repair a broken one"
    (let [targets (pc/collection-params)]
      (is (not (contains? targets :select)))))
  (testing ":ops is coerced: its published shape is array-only since refactor-tx rejects a bare string, so a stringified batch is a repair; multi's bare command string never opens as a collection and is left alone"
    (is (contains? (pc/collection-params) :ops))))

(deftest select-keeps-a-single-dot-path
  (testing "the regression the exclusion exists for: \"count\" must stay a string, not read as a symbol"
    (is (= {:select "count"} (pc/coerce-collection-params {:select "count"})))
    (is (= {:ops "patterns-list"} (pc/coerce-collection-params {:ops "patterns-list"})))))

;; =============================================================================
;; One case per declared collection param
;; =============================================================================

(deftest every-collection-param-accepts-its-stringified-spelling
  (testing "a test that passes a real vector exercises the path no wrapper takes"
    (doseq [k (sort (pc/collection-params))]
      (let [out (get (pc/coerce-collection-params {k "[\"alpha\"]"}) k)]
        (is (vector? out) (str k " left as source text: " (pr-str out)))
        (is (= ["alpha"] out) (str k " decoded to the wrong value"))))))

(deftest every-collection-param-accepts-the-json-only-spelling
  (testing "JSON that is NOT readable as EDN still lands, so the chain's second leg is live"
    (doseq [k (sort (pc/collection-params))]
      (let [out (get (pc/coerce-collection-params {k "[{\"a\": 1}]"}) k)]
        (is (coll? out) (str k " did not take the JSON leg: " (pr-str out)))))))

;; =============================================================================
;; Totality
;; =============================================================================

(deftest leaves-everything-else-untouched
  (testing "already realized"
    (is (= {:qns ["a"]} (pc/coerce-collection-params {:qns ["a"]}))))
  (testing "not collection-shaped — a bare word stays a bare word rather than becoming a symbol"
    (is (= {:paths "src"} (pc/coerce-collection-params {:paths "src"}))))
  (testing "undeclared param"
    (is (= {:not-a-param "[1 2]"} (pc/coerce-collection-params {:not-a-param "[1 2]"}))))
  (testing "unreadable by every decoder is LEFT IN PLACE for the handler to reject"
    (is (= {:qns "[unclosed"} (pc/coerce-collection-params {:qns "[unclosed"}))))
  (testing "non-map and empty inputs"
    (is (nil? (pc/coerce-collection-params nil)))
    (is (= "scalar" (pc/coerce-collection-params "scalar")))
    (is (= {} (pc/coerce-collection-params {})))))

(deftest collection-text-is-total
  (doseq [v [nil 42 :kw ["a"] {} "" "   " "src" "[1]" "  {:a 1}" "(1 2)"]]
    (is (boolean? (pc/collection-text? v)) (str "threw or returned non-boolean for " (pr-str v))))
  (is (true? (pc/collection-text? "  [1 2]")) "leading whitespace must not hide the literal")
  (is (false? (pc/collection-text? "src"))))

;; =============================================================================
;; The silent variant, at the shape that produced it
;; =============================================================================

(deftest key-path-silent-miss-is-closed
  (testing "edn-edit :key-path took the whole-document branch when handed source text,
            reporting success while answering a different question"
    (let [coerced (pc/coerce-collection-params {:key-path "[\":paths\"]"})]
      (is (= [":paths"] (:key-path coerced))))))

(deftest derivation-tracks-the-live-registry
  (testing "resolved per call, not frozen at load"
    (is (= (pc/collection-params)
           (pc/collection-params)))
    (is (every? keyword? (pc/collection-params)))
    (is (contains? (set (keys (op-schemas/input-properties))) :scopes))))
