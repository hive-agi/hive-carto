;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.id-uniqueness-test
  "Tests for the id-uniqueness detector — pure-side checks against an
   injected query-fn so we don't need a live qdrant carto store."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.detectors.id-uniqueness :as iu]
            [clojure.string :as str]
            [clojure.java.io :as io])
  (:import [java.util UUID]))

(defn- entry [qn scope id]
  {:id   id
   :tags ["carto" (str "qn:" qn) (str "scope:project:" scope)]})

(defn- with-store
  "Bind the detector's `fetch-entries` to a constant collection for the
   duration of `body`. Held in the detector ns (not the foreign carto-facade)
   so we don't couple to hive-mcp's vectordb at compile time."
  [entries body-fn]
  (with-redefs [iu/fetch-entries (fn [_scope] entries)]
    (body-fn)))

(deftest no-duplicates-empty
  (testing "empty store ⇒ no findings"
    (with-store []
      #(is (empty? (iu/run-fn {:scope "x"}))))))

(deftest no-duplicates-singletons
  (testing "every (qn, scope) appears exactly once ⇒ no findings"
    (with-store [(entry "a/b" "s" (str (UUID/randomUUID)))
                  (entry "c/d" "s" (str (UUID/randomUUID)))]
      #(is (empty? (iu/run-fn {:scope "s"}))))))

(deftest duplicates-are-flagged
  (testing "two entries for the same (qn, scope) ⇒ one finding"
    (let [qn "demo/foo"
          scope "s"
          ids [(str (UUID/randomUUID)) (str (UUID/randomUUID))]]
      (with-store (mapv #(entry qn scope %) ids)
        #(let [findings (iu/run-fn {:scope scope})]
           (is (= 1 (count findings)))
           (let [f (first findings)]
             (is (= qn (:qn f)))
             (is (= 2 (:duplicate-count f)))
             (is (= 1.0 (:confidence f)))
             (is (= (cid/canonical-id qn scope) (:canonical-id f)))
             (is (= (set ids) (set (:ids f))))))))))

(deftest different-scopes-are-distinct-groups
  (testing "same qn in different scopes does NOT count as duplicate"
    (with-store [(entry "demo/foo" "s1" (str (UUID/randomUUID)))
                  (entry "demo/foo" "s2" (str (UUID/randomUUID)))]
      #(is (empty? (iu/run-fn {:scope "s1"}))))))

(deftest entries-without-qn-tag-ignored
  (testing "file-hash entries (no qn-tag) are skipped"
    (with-store [(entry "demo/foo" "s" (str (UUID/randomUUID)))
                  {:id "h" :tags ["carto" "hash" "file:/x.clj"]}]
      #(is (empty? (iu/run-fn {:scope "s"}))))))

(deftest ns-docstring-has-no-dangling-refs
  (testing "every backticked fully-qualified ref in the detector ns docstring
            names a namespace that exists on the classpath"
    (let [doc    (:doc (meta (find-ns 'hive-carto.cartography.detectors.id-uniqueness)))
          refs   (->> (re-seq #"`([a-zA-Z0-9.-]+\.[a-zA-Z0-9.-]+)/[^`\s]+`" (or doc ""))
                      (map second)
                      distinct)
          on-cp? (fn [ns-str]
                   (let [base (-> ns-str (str/replace "-" "_") (str/replace "." "/"))]
                     (boolean (some #(io/resource (str base %)) [".clj" ".cljc" ".cljs"]))))]
      (is (seq refs) "sanity: ns docstring carries fully-qualified refs")
      (doseq [ns-str refs]
        (is (on-cp? ns-str)
            (str "dangling namespace reference in id-uniqueness ns docstring: " ns-str))))))
