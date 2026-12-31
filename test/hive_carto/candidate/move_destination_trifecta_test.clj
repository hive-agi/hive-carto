;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.move-destination-trifecta-test
  "Trifecta contract for `composition/move-destination?`
: a form moves only into a file of its
   OWN dialect or into the portable .cljc, never across compilation targets.

   Facets:
   - golden:   the verdict for representative source/candidate pairs
   - property: for every pair of syntax dialects, the verdict is exactly
               (candidate is not the source) AND (same dialect OR .cljc)
   - mutation: the pre-fix 'any Clojure syntax' rule and a same-dialect-only
               rule (drops .cljc) are both caught"
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-carto.candidate.composition :as composition]
            [hive-shape.fs.source-exts :as ext]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn verdict
  "Subject: [source-file candidate] -> {:pair input :destination? bool}. The
   input rides along so the property can state the law over the output."
  [[source-file candidate :as pair]]
  {:pair pair
   :destination? (composition/move-destination? source-file candidate)})

(def ^:private cases
  {:clj->clj      ["/r/src/a/own.clj" "/r/src/a/sib.clj"]
   :clj->cljc     ["/r/src/a/own.clj" "/r/src/a/sib.cljc"]
   :clj->cljs     ["/r/src/a/own.clj" "/r/src/a/sib.cljs"]
   :clj->bb       ["/r/src/a/own.clj" "/r/src/a/sib.bb"]
   :cljs->cljc    ["/r/src/a/own.cljs" "/r/src/a/sib.cljc"]
   :cljs->clj     ["/r/src/a/own.cljs" "/r/src/a/sib.clj"]
   :cljd->cljd    ["/r/src/a/own.cljd" "/r/src/a/sib.cljd"]
   :cljc->clj     ["/r/src/a/own.cljc" "/r/src/a/sib.clj"]
   :cljc->cljc    ["/r/src/a/own.cljc" "/r/src/a/sib.cljc"]
   :self          ["/r/src/a/own.clj" "/r/src/a/own.clj"]
   :not-source    ["/r/src/a/own.clj" "/r/src/a/notes.md"]
   :edn-candidate ["/r/src/a/own.clj" "/r/src/a/config.edn"]
   :nil-candidate ["/r/src/a/own.clj" nil]})

(def ^:private syntax-exts (vec (sort ext/clojure-syntax-exts)))

(def ^:private gen-pair
  (gen/fmap (fn [[se ce same?]]
              (let [src (str "/r/src/a/own" se)]
                [src (if same? src (str "/r/src/a/sib" ce))]))
            (gen/tuple (gen/elements syntax-exts)
                       (gen/elements syntax-exts)
                       (gen/frequency [[1 (gen/return true)]
                                       [9 (gen/return false)]]))))

(defn- ext-of [p] (some #(when (str/ends-with? p %) %) syntax-exts))

(defn- law-holds?
  "Property predicate over the subject's output."
  [{[src cand] :pair destination? :destination?}]
  (= (boolean (and (not= src cand)
                   (or (= (ext-of src) (ext-of cand))
                       (= ".cljc" (ext-of cand)))))
     destination?))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta move-destination-contract
  hive-carto.candidate.move-destination-trifecta-test/verdict
  {:golden-path   "test/golden/candidate/move-destination.edn"
   :cases         cases
   :gen           gen-pair
   :pred          law-holds?
   :property-type :pred
   :num-tests     200
   :mutations
   [["any-clojure-syntax"
     (fn [[src cand :as pair]]
       {:pair pair
        :destination? (boolean (and (string? cand) (ext/clojure-syntax-ext? cand)
                                    (not= src cand)))})]
    ["same-dialect-only"
     (fn [[src cand :as pair]]
       {:pair pair
        :destination? (boolean (and (string? cand) (not= src cand)
                                    (= (ext/dialect-of-path src)
                                       (ext/dialect-of-path cand))))})]]})
