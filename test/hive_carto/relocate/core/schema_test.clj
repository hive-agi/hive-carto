;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.core.schema-test
  "Free coverage for every relocate value object: each schema in the bundle is
   generatable AND self-validates its own generated values, plus a handful of
   explicit positive/negative conformance anchors."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-carto.relocate.core.schema :as sc]))

(deftest every-schema-generates-and-self-validates
  (doseq [[k s] sc/schemas]
    (testing k
      (dotimes [seed 25]
        (let [v (mg/generate s {:seed seed})]
          (is (m/validate s v)
              (str k " failed to self-validate generated value: " (pr-str v))))))))

(deftest explicit-conformance-anchors
  (testing "Sigma"
    (is (sc/valid? :relocate/sigma {:sigma/prefix-map [["a" "b"]]}))
    (is (not (sc/valid? :relocate/sigma {:sigma/prefix-map [["" "b"]]})))
    (is (not (sc/valid? :relocate/sigma {:sigma/prefix-map [["a"]]}))))
  (testing "RelKind is the 6-value enum with the dialects + edn + opaque"
    (is (every? #(m/validate sc/RelKind %) [:clj :cljc :cljs :cljel :edn :opaque]))
    (is (not (m/validate sc/RelKind :java))))
  (testing "RepoRef source-roots may be nil (fresh target repo, G2)"
    (is (sc/valid? :relocate/repo-ref {:repo/id :x :repo/root "/r" :repo/source-roots nil}))
    (is (sc/valid? :relocate/repo-ref {:repo/id :x :repo/root "/r" :repo/source-roots ["src"]})))
  (testing "Bootstrap enum"
    (is (every? #(m/validate sc/Bootstrap %) [:existing :create]))
    (is (not (m/validate sc/Bootstrap :maybe))))
  (testing "Relocation"
    (is (sc/valid? :relocate/relocation
                   {:rel/from-ns "a.b" :rel/to-ns "c.b"
                    :rel/from "/x/a/b.clj" :rel/to "/y/c/b.clj" :rel/kind :clj}))
    (is (not (sc/valid? :relocate/relocation
                        {:rel/from-ns "a" :rel/to-ns "c"
                         :rel/from "" :rel/to "/y" :rel/kind :clj})))))
