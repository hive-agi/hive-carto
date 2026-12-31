;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.multi-search-contract-test
  "Contract-driven facets for `cartography.multi-search`, read back from its
   own `m/=>` contracts through `contract-io`. The multi-search trifecta /
   exact / lexical-fallback tests keep the pipeline scenarios; this ns pins
   the hit algebra and gates contract coverage over the file. The pipeline
   case runs on stub collectors over one explicit scope, so nothing resolves
   against the host filesystem or the cwd."
  (:require [clojure.test :refer [deftest is]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.test-support.contract-io :as cio]))

;; THEOREM: ns-of and name-of split a qualified name at its LAST slash and
;; reassemble it; anything without a slash has neither part.
(hst/deftrifecta-from-schema ns-of-splits-at-the-last-slash
  ms/ns-of
  {:in  (cio/in #'ms/ns-of)
   :out (cio/out #'ms/ns-of)
   :rel (fn [[qn] out]
          (if (and (string? qn) (.contains ^String qn "/"))
            (= qn (str out "/" (ms/name-of qn)))
            (nil? out)))
   :num-tests 200})

;; THEOREM: merge-hits never answers two hits with the same key, and keeps
;; every input key.
(hst/deftrifecta-from-schema merge-hits-dedupes-by-key
  ms/merge-hits
  {:in  (cio/in #'ms/merge-hits)
   :out (cio/out #'ms/merge-hits)
   :rel (fn [[hits] out]
          (and (apply distinct? (map ms/hit-key (cons {:qn "sentinel/x"} out)))
               (= (set (map ms/hit-key hits)) (set (map ms/hit-key out)))))
   :num-tests 200})

;; THEOREM: ranking is sorted by score descending and never exceeds the cap.
(hst/deftrifecta-from-schema rank-merged-sorts-and-caps
  ms/rank-merged
  {:in  (cio/in #'ms/rank-merged)
   :out (cio/out #'ms/rank-merged)
   :rel (fn [[merged _ limit] out]
          (and (<= (count out) (min (count merged) (or limit 50)))
               (= (map :score out) (sort > (map :score out)))))
   :num-tests 200})

;; THEOREM: derive-modes never answers an empty plan: a bare request falls
;; back to the tag leg.
(hst/deftrifecta-from-schema derive-modes-is-never-empty
  ms/derive-modes
  {:in  (cio/in #'ms/derive-modes)
   :out (cio/out #'ms/derive-modes)
   :rel (fn [[{:keys [modes]}] out]
          (or (seq modes) (seq out)))
   :num-tests 200})

(def ^:private stub-collectors
  {:tag-fn        (fn [_] [{:qn "a.b/scan-files!" :file "src/a/b.clj" :line 3 :type "defn" :scope "cov-ms"}])
   :semantic-fn   (fn [_] [{:qn "a.b/scan-files!" :ns "a.b" :name "scan-files!" :score 0.8}
                           {:qn "c.d/other" :ns "c.d" :name "other" :score 0.4}])
   :structural-fn (fn [_] [])
   :scope->dir-fn (constantly nil)
   :kg-rank-fn    (fn [_] {:qn->caller-cnt {}})})

(deftest pipeline-on-stub-collectors
  (let [out (ms/multi-search {:scopes ["cov-ms"] :query "scan-files!"} stub-collectors)]
    (is (= ["cov-ms"] (:scopes out)) "an explicit scope never consults the cwd")
    (is (= [:semantic :tag] (:modes-run out)))
    (is (= "a.b/scan-files!" (:qn (first (:results out)))) "the exact-name hit ranks first")
    (is (true? (:exact-name? (first (:results out)))))
    (is (= #{:tag :embedding} (:sources (first (:results out)))) "both legs merged into one hit")
    (is (= [] (:errors out)))))

(deftest small-pins
  (is (= ["a" "b"] (ms/query-vec {:query " a " :queries ["b" "" nil "a"]})))
  (is (nil? (ms/exact-query-name "retry backoff")) "prose is never an exact name")
  (is (= "derive-x" (ms/exact-query-name "ns.a/derive-x")))
  (is (nil? (ms/resolve-scope-dir 42)))
  (is (= [:qn "s" "a/b"] (ms/hit-key {:scope "s" :qn "a/b"})))
  (is (= [:loc "s" "f.clj" 3] (ms/hit-key {:scope "s" :qn "" :file "f.clj" :line 3}))))

(deftest-contract-coverage every-multi-search-fn-is-contracted
  {:paths  ["src/hive_carto/cartography/multi_search.clj"]
   :exempt {}})
