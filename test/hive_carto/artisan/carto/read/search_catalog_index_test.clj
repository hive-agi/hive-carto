;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.read.search-catalog-index-test
  "CARTO-SEARCH-INDEX: the index-backed candidate read keeps EXACTLY the rows,
   in exactly the order, of the full catalog walk it replaces, over random
   catalogs and random ns/name patterns."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.artisan.carto.read.resolve :as resolve]
            [hive-carto.artisan.carto.read.search :as search]))

(def ^:private segs ["a" "ab" "b" "core" "scan" "x-y" "a.b" "q*"])

(def ^:private gen-ns
  (gen/fmap #(str/join "." %) (gen/vector (gen/elements segs) 1 4)))

(def ^:private gen-name
  (gen/elements ["f" "foo" "foo-bar" "bar" "resolve-lsp" "x!" "*ctx*" "a.b"]))

(def ^:private gen-entry
  (gen/let [n gen-ns, nm gen-name, no-ns? (gen/frequency [[9 (gen/return false)] [1 (gen/return true)]])
            no-qn? (gen/frequency [[9 (gen/return false)] [1 (gen/return true)]])]
    {:id (str (random-uuid))
     :tags (cond-> ["carto"]
             (not no-ns?) (conj (str "ns:" n))
             (not no-qn?) (conj (str "qn:" n "/" nm)))}))

(def ^:private gen-ns-pattern
  (gen/one-of [(gen/return nil) (gen/return "")
               gen-ns
               (gen/fmap #(str "=" %) gen-ns)
               (gen/fmap #(str "*" % "*") (gen/elements segs))
               (gen/fmap #(str % ".*") gen-ns)
               (gen/fmap #(subs % 0 (max 1 (dec (count %)))) gen-ns)]))

(def ^:private gen-name-pattern
  (gen/one-of [(gen/return nil) gen-name
               (gen/fmap #(str "/" % "/") (gen/elements ["foo" "^b" "lsp$" "o+"]))
               (gen/fmap #(str "*" % "*") (gen/elements ["oo" "a" "-"]))]))

(defn- name-pred [p] (first (#'search/name-pattern->pred p)))

(defn- fn-name [e]
  (when-let [qn (resolve/extract-tag "qn:" (:tags e))]
    (let [i (str/last-index-of qn "/")] (if i (subs qn (inc i)) qn))))

(defn- full-walk
  "The pre-index semantics: every catalog row tested by both matchers."
  [entries ns-pattern name-pattern]
  (let [ns-match? (#'search/ns-pattern->matcher ns-pattern)
        np        (name-pred name-pattern)]
    (filterv #(and (ns-match? (resolve/extract-tag "ns:" (:tags %)))
                   (np (fn-name %)))
             entries)))

(defn- indexed-walk [pids entries ns-pattern name-pattern]
  (let [ns-match? (#'search/ns-pattern->matcher ns-pattern)
        np        (name-pred name-pattern)]
    (filterv #(and (ns-match? (resolve/extract-tag "ns:" (:tags %)))
                   (np (fn-name %)))
             (#'search/catalog-candidates pids entries ns-pattern name-pattern np))))

(defspec index-backed-candidates-equal-full-walk 300
  (prop/for-all [entries (gen/fmap vec (gen/vector gen-entry 0 60))
                 nsp     gen-ns-pattern
                 nmp     gen-name-pattern]
    ;; a fresh pid per trial: the positional index is memoized per catalog
    (let [pids [(str "t-" (random-uuid))]]
      (= (full-walk entries nsp nmp)
         (indexed-walk pids entries nsp nmp)))))

(deftest candidates-are-a-subsequence-in-catalog-order
  (testing "a prefix read keeps catalog order across several namespaces"
    (let [es   [{:tags ["ns:a.b" "qn:a.b/f"]} {:tags ["ns:a" "qn:a/g"]}
                {:tags ["ns:a.c" "qn:a.c/h"]} {:tags ["ns:b" "qn:b/i"]}
                {:tags ["ns:a.b" "qn:a.b/j"]}]
          got  (#'search/catalog-candidates ["order-t"] es "a." nil (constantly true))]
      (is (= [(es 0) (es 2) (es 4)] got)))))
