;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.kondo-outline-spans-test
  "Contract for attributing a call to the FORM it sits in when clj-kondo will
   not say.

   kondo reports :from-var only for a usage inside a form that DEFINES A VAR.
   A call inside a defmethod body carries none — and kondo emits no
   var-definition for a defmethod either, so no span built from var-definitions
   can ever enclose it. Such calls were dropped outright: a defmethod could
   call anything and appear in no callers list.

   Carto's own outline has no such blind spot — it enumerates every top-level
   form and already addresses each canonically — so it is the span source."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.kondo-data :as kd]))

(def ^:private enclosing-form #'kd/enclosing-form)
(def ^:private form-caller-fn #'kd/form-caller-fn)

;; A defmethod-shaped outline, as hive-shape reports it.
(def ^:private facets-forms
  [{:name "qa-facet"  :type :defmulti   :line 10 :end-line 14}
   {:name "qa-facet"  :type :defmethod  :line 20 :end-line 40 :dispatch ":qa/trifecta"}
   {:name "qa-facet"  :type :defmethod  :line 42 :end-line 60 :dispatch ":qa/property"}
   {:name "plain"     :type :defn       :line 62 :end-line 70}
   {:name nil         :type :other      :line 72 :end-line 74}])

(defn- outline-stub [forms-by-file]
  (fn [{:keys [file]}]
    (when-let [forms (get forms-by-file file)]
      {:forms forms})))

;; ---------------------------------------------------------------------------
;; Spans
;; ---------------------------------------------------------------------------

(deftest spans-cover-every-named-outline-form
  (let [spans (kd/outline-form-spans (outline-stub {"a.clj" facets-forms}) ["a.clj"])]
    (is (= 4 (count (get spans "a.clj")))
        "the unnamed :other form contributes no span")
    (is (= #{[10 14] [20 40] [42 60] [62 70]}
           (set (map (juxt :row :end-row) (get spans "a.clj")))))))

(deftest spans-degrade-rather-than-throw
  (testing "no outline fn at all"
    (is (= {} (kd/outline-form-spans nil ["a.clj"]))))
  (testing "a file the outline cannot read contributes nothing"
    (is (= {} (kd/outline-form-spans (outline-stub {}) ["missing.clj"]))))
  (testing "a file whose forms are all unnamed contributes no entry"
    (is (= {} (kd/outline-form-spans
               (outline-stub {"a.clj" [{:name nil :type :other :line 1 :end-line 2}]})
               ["a.clj"])))))

;; ---------------------------------------------------------------------------
;; Enclosure
;; ---------------------------------------------------------------------------

(deftest enclosure-picks-the-innermost-form-in-the-same-file
  (let [spans (kd/outline-form-spans (outline-stub {"a.clj" facets-forms}) ["a.clj"])
        at    (fn [file row] (enclosing-form spans {:filename file :row row}))]
    (testing "a body row lands in its own defmethod"
      (is (= ":qa/trifecta" (:dispatch (at "a.clj" 25))))
      (is (= ":qa/property" (:dispatch (at "a.clj" 50)))))
    (testing "the HEAD row is excluded, so the defining macro is never a callee"
      (is (nil? (at "a.clj" 20))))
    (testing "a row between forms encloses nothing"
      (is (nil? (at "a.clj" 41))))
    (testing "enclosure is per-file, never by row alone"
      (is (nil? (at "other.clj" 25))))
    (testing "a usage with no row encloses nothing"
      (is (nil? (enclosing-form spans {:filename "a.clj"}))))))

;; ---------------------------------------------------------------------------
;; The caller name
;; ---------------------------------------------------------------------------

(deftest the-caller-name-carries-the-dispatch-discriminator
  (testing "a defmethod is named exactly as the index addresses it"
    (is (= "qa-facet::qa/trifecta"
           (form-caller-fn (second facets-forms) 'acme.facets))))
  (testing "an ordinary form keeps its plain name"
    (is (= "plain" (form-caller-fn (nth facets-forms 3) 'acme.facets))))
  (testing "no caller ns means no name — never a half-qualified guess"
    (is (nil? (form-caller-fn (second facets-forms) nil)))
    (is (nil? (form-caller-fn (second facets-forms) "")))))

;; ---------------------------------------------------------------------------
;; The projection
;; ---------------------------------------------------------------------------

(def ^:private defmethod-analysis
  "kondo's view of a file whose calls live in defmethod bodies: no :from-var,
   and NO var-definition for the methods themselves."
  {:var-definitions
   [{:ns 'acme.facets :name 'qa-facet :filename "a.clj"
     :row 10 :col 1 :end-row 14 :defined-by 'clojure.core/defmulti}
    {:ns 'acme.facets :name 'plain :filename "a.clj"
     :row 62 :col 1 :end-row 70 :defined-by 'clojure.core/defn}]
   :var-usages
   [{:from 'acme.facets :to 'acme.rows :name 'build
     :filename "a.clj" :row 25 :col 5}
    {:from 'acme.facets :to 'acme.rows :name 'build
     :filename "a.clj" :row 50 :col 5}
    {:from 'acme.facets :from-var 'plain :to 'clojure.core :name 'inc
     :filename "a.clj" :row 63 :col 3}
    ;; nothing encloses this one
    {:from 'acme.facets :to 'clojure.core :name 'println
     :filename "a.clj" :row 41 :col 1}]})

(deftest defmethod-bodies-become-first-class-callers
  (let [spans (kd/outline-form-spans (outline-stub {"a.clj" facets-forms}) ["a.clj"])
        {:keys [call-graph]} (kd/analysis->lsp-data defmethod-analysis
                                                   {:form-spans spans})]
    (is (= [{:caller-ns 'acme.facets :caller-fn "qa-facet::qa/trifecta"
             :callee-ns 'acme.rows :callee-fn 'build
             :file "file://a.clj" :row 25 :col 5}
            {:caller-ns 'acme.facets :caller-fn "qa-facet::qa/property"
             :callee-ns 'acme.rows :callee-fn 'build
             :file "file://a.clj" :row 50 :col 5}
            {:caller-ns 'acme.facets :caller-fn 'plain
             :callee-ns 'clojure.core :callee-fn 'inc
             :file "file://a.clj" :row 63 :col 3}]
           call-graph)
        "two sibling methods are DISTINCT callers, not one collapsed defmulti")
    (testing "a usage nothing encloses is still dropped"
      (is (not-any? #(= 'println (:callee-fn %)) call-graph)))))

(deftest the-one-arity-behaves-exactly-as-before
  (testing "with no spans the defmethod calls are dropped, as they always were"
    (let [{:keys [call-graph]} (kd/analysis->lsp-data defmethod-analysis)]
      (is (= ['plain] (map :caller-fn call-graph)))))
  (testing "and the 2-arity with no :form-spans is the same thing"
    (is (= (kd/analysis->lsp-data defmethod-analysis)
           (kd/analysis->lsp-data defmethod-analysis {})))))

(deftest kondos-own-attribution-always-wins
  (testing "a usage kondo attributed is never re-attributed to its enclosing form"
    (let [spans (kd/outline-form-spans
                 (outline-stub {"a.clj" [{:name "outer" :type :defn :line 1 :end-line 99}]})
                 ["a.clj"])
          {:keys [call-graph]}
          (kd/analysis->lsp-data
           {:var-definitions []
            :var-usages [{:from 'acme.facets :from-var 'plain
                          :to 'clojure.core :name 'inc
                          :filename "a.clj" :row 50 :col 3}]}
           {:form-spans spans})]
      (is (= ['plain] (map :caller-fn call-graph))))))
