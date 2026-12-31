;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.kernel.errors-trifecta-test
  "Schema-derived facets for the closed :carto/* taxonomy, driven by the
   contracts registered in kernel.errors, plus the coverage gate over the
   whole artisan/carto/kernel directory."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-carto.artisan.carto.kernel.errors :as errors]
            [hive-carto.test-support.contract-io :as cio]))

(def ^:private tags
  #{:carto/budget-exhausted :carto/enrich-truncated :carto/query-failed
    :carto/no-carto :carto/write-conflict})

;; THEOREM: membership is exactly the five-tag closed set.
(hst/deftrifecta-from-schema carto-tag-is-the-closed-set
  errors/carto-tag?
  {:in  [:or (into [:enum] (sort tags)) :keyword :string]
   :out (cio/out #'errors/carto-tag?)
   :rel (fn [tag out] (= out (contains? tags tag)))
   :num-tests 200})

;; THEOREM: an err built from a known tag carries it in both slots when the
;; data map does not override them.
(hst/deftrifecta-from-schema carto-err-carries-its-tag
  errors/carto-err
  {:in  [:cat (into [:enum] (sort tags))
         [:maybe [:map [:message {:optional true} :string]
                  [:stage {:optional true} :keyword]]]]
   :out (cio/out #'errors/carto-err 1)
   :rel (fn [[tag data] out]
          (and (= tag (:error out) (:carto/tag out))
               (= (:message data) (:message out))))
   :num-tests 200})

;; THEOREM: an unanswered read is :carto/query-failed at its stage; an
;; answered one is ok over the value, untouched.
(hst/deftrifecta-from-schema store-result-splits-on-unanswered
  errors/store-result
  {:in  [:cat :boolean :keyword [:vector :int]]
   :out (cio/out #'errors/store-result)
   :rel (fn [[unanswered? stage value] out]
          (if unanswered?
            (and (= :carto/query-failed (:error out)) (= stage (:stage out)))
            (= {:ok value} out)))
   :golden-path "test/golden/artisan/carto/kernel/store-result.edn"
   :num-tests 200})

;; THEOREM: attach then read gives the Result back on a coll; a non-IObj
;; passes through unchanged and reads nil.
(hst/deftrifecta-from-schema attach-result-round-trips
  errors/attach-result
  {:in  [:cat [:or [:vector :int] [:map-of :keyword :int] :int :string]
         [:or [:map [:ok :int]] [:map [:error [:= :carto/no-carto]] [:carto/tag [:= :carto/no-carto]]]]]
   :out :any
   :rel (fn [[coll r] out]
          (if (instance? clojure.lang.IObj coll)
            (and (= coll out) (= r (errors/result-of out)))
            (and (identical? coll out) (nil? (errors/result-of out)))))
   ;; :out is :any (the coll is returned as given): no mutants to derive.
   :mutation false
   :num-tests 200})

(deftest ok-and-err-are-disjoint-arms
  (testing "each arm validates as itself and is refused by the other predicate"
    (doseq [tag tags]
      (let [e (errors/carto-err tag)]
        (is (errors/err? e))
        (is (not (errors/ok? e)))))
    (is (errors/ok? (errors/carto-ok nil)))
    (is (not (errors/err? (errors/carto-ok 1))))
    (is (thrown? clojure.lang.ExceptionInfo (errors/carto-err :carto/unknown)))))

(deftest capture-run-results-sees-only-its-own-records
  (errors/reset-last-results!)
  (let [{:keys [value results]}
        (errors/capture-run-results
         #(do (errors/record-result! ::a (errors/carto-ok 1))
              (errors/record-result! ::b (errors/carto-err :carto/no-carto))
              :v))]
    (is (= :v value))
    (is (= [::a ::b] (mapv first results)))
    (is (every? (comp integer? :at second) results))
    (is (= #{::a ::b} (set (keys (errors/snapshot))))))
  (is (= {} (errors/reset-last-results!))))

;; BUG recorded on the card (not fixed): a data map carrying :error replaces
;; the tag, so the closed taxonomy can be escaped through `data`.
(deftest carto-err-data-overrides-the-tag-current-behaviour
  (is (= 1 (:error (errors/carto-err :carto/no-carto {:error 1})))))

;; The hive-carto-02 gate for the kernel directory: every public fn is
;; contracted, and no exemption is needed.
(deftest-contract-coverage every-kernel-fn-is-contracted
  {:paths  ["src/hive_carto/artisan/carto/kernel"]
   :exempt {}})
