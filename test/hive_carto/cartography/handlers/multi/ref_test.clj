(ns hive-carto.cartography.handlers.multi.ref-test
  "Ref grammar: the shipped rules, the LSP contract every rule owes, path
   resolution, and the OCP seam."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.multi.ref :as ref]))

;; =============================================================================
;; LSP: the contract every IRefRule owes, checked over EVERY registered rule
;; =============================================================================

(def ^:private hostile
  "Values a rule must tolerate without throwing."
  [nil 42 :keyword 'sym {} [] #{} "" "not a ref" "$" "$x" "$ref:" "$ref:$x"])

(deftest every-registered-rule-is-total
  (doseq [id (ref/registered-rules)]
    (testing (str "rule " id)
      (doseq [x hostile]
        (is (nil? (ref/parse x))
            (str "no rule may claim " (pr-str x)))))))

(deftest a-rule-that-claims-a-value-returns-an-index
  (doseq [s ["$ref:$0" "$ref:$3.a.b" "$0" "$12"]]
    (let [{:keys [index]} (ref/parse s)]
      (is (int? index) s)
      (is (nat-int? index) s))))

;; =============================================================================
;; Shipped spellings
;; =============================================================================

(deftest both-spellings-ship
  (is (= [:explicit :short] (ref/registered-rules))))

(deftest parse-reads-both-spellings
  (is (= {:index 0 :path "results.0.qn"} (ref/parse "$ref:$0.results.0.qn")))
  (is (= {:index 2 :path nil} (ref/parse "$ref:$2")))
  (is (= {:index 1 :path nil} (ref/parse "$1"))))

;; =============================================================================
;; Path resolution
;; =============================================================================

(deftest path-get-walks-maps-and-sequentials
  (let [data {:results [{:qn "a/b"} {:qn "c/d"}] :count 2 :nil-valued nil}]
    (is (= "c/d" (ref/path-get data "results.1.qn")))
    (is (= 2 (ref/path-get data "count")))
    (is (= data (ref/path-get data nil)))
    (testing "a present key holding nil is a HIT, not a miss"
      (is (nil? (ref/path-get data "nil-valued"))))
    (testing "a missing segment is the miss sentinel, never nil-as-success"
      (is (= ref/miss (ref/path-get data "results.9.qn")))
      (is (= ref/miss (ref/path-get data "nope")))
      (is (= ref/miss (ref/path-get data "count.deeper"))))))

;; =============================================================================
;; Substitution
;; =============================================================================

(def ^:private prior
  [{:i 0 :ok? true :result {:results [{:qn "a/b"}] :count 1}}])

(deftest resolve-in-substitutes-or-fails-loudly
  (is (= {:qn "a/b"} (:params (ref/resolve-in {:qn "$ref:$0.results.0.qn"} prior))))
  (is (= {:whole {:results [{:qn "a/b"}] :count 1}}
         (:params (ref/resolve-in {:whole "$0"} prior))))
  (testing "refs nested inside collections are substituted too"
    (is (= {:qns ["a/b"]} (:params (ref/resolve-in {:qns ["$ref:$0.results.0.qn"]} prior)))))
  (testing "an unresolvable ref is an error, never a nil param"
    (is (:error (ref/resolve-in {:qn "$ref:$0.results.9.qn"} prior)))
    (is (:error (ref/resolve-in {:qn "$ref:$5.x"} prior))))
  (testing "params with no refs pass through untouched"
    (is (= {:qn "plain/value"} (:params (ref/resolve-in {:qn "plain/value"} prior))))))

(deftest any-ref-sees-into-collections
  (is (ref/any-ref? {:qns ["$0"]}))
  (is (ref/any-ref? {:a {:b "$ref:$1.x"}}))
  (is (not (ref/any-ref? {:qn "a/b" :limit 5}))))

;; =============================================================================
;; OCP: a new spelling is a registration, not an edit
;; =============================================================================

(defrecord LastRefRule []
  ref/IRefRule
  (rule-id [_] ::last)
  (read-ref [_ x] (when (= "$last" x) {:index 0 :path nil})))

(deftest a-new-rule-needs-no-edit-to-the-existing-ones
  (let [before (ref/registered-rules)]
    (try
      (ref/register-rule! (->LastRefRule))
      (is (= {:index 0 :path nil} (ref/parse "$last")))
      (is (= {:index 0 :path "results.0.qn"} (ref/parse "$ref:$0.results.0.qn"))
          "the shipped rules still read exactly as before")
      (finally
        (ref/deregister-rule! ::last)))
    (is (= before (ref/registered-rules)) "and the chain is restored")))
