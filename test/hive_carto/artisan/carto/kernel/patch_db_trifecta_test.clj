;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.kernel.patch-db-trifecta-test
  "Schema-derived facets for kernel.patch-db and the projection helpers of
   kernel.patch, driven by their registered contracts. Inputs are patches
   built from a small op table; the table rides along as metadata so each
   relation states the answer independently of the subject."
  (:require [clojure.string]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [malli.generator :as mg]
            [hive-schemas.test :as hst]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.kernel.patch-db :as patch-db]
            [hive-carto.test-support.contract-io :as cio]))

(def ^:private OpSpec
  [:tuple [:enum :patch/delete-form :patch/replace-form]
   [:enum "a.b/f" "a.b/g" "c.d/h"]
   [:maybe [:enum "src/a/b.clj" "src/c/d.clj"]]])

(defn- op [[variant qn file]]
  (patch/carto-patch variant (cond-> {:qn qn} file (assoc :file file))))

(defn- build [specs]
  (with-meta (apply patch/concat-patch (map op specs)) {:specs specs}))

(def ^:private gen-specs (mg/generator [:vector {:max 5} OpSpec]))

(def ^:private GenPatch
  [:and {:gen/gen (gen/fmap build gen-specs)} patch/CartoPatchSchema])

(def ^:private GenDb
  [:and {:gen/gen (gen/fmap (fn [specs] (with-meta (patch-db/patch-db (build specs)) {:specs specs}))
                            gen-specs)}
   patch-db/PatchDb])

(defn- specs-of [x] (:specs (meta x)))

;; THEOREM: the projection keeps every atomic op, in order, indexed 0..n-1.
(hst/deftrifecta-from-schema patch-db-indexes-in-order
  #'patch-db/patch-db
  {:in  [:cat GenPatch]
   :out (cio/out #'patch-db/patch-db)
   :rel (fn [[p] db]
          (let [specs (specs-of p)
                tx    (:carto.db/tx-data db)]
            (and (= (count specs) (count tx))
                 (= (range (count specs)) (map :carto.op/index tx))
                 (= (map first specs) (map :carto.op/variant tx))
                 (= (map second specs) (map :carto.op/qn tx)))))
   :num-tests 200})

;; THEOREM: touched qns are exactly the qns the ops name.
(hst/deftrifecta-from-schema touched-qns-match-the-ops
  #'patch-db/touched-qns
  {:in  GenDb
   :out (cio/out #'patch-db/touched-qns)
   :rel (fn [db out] (= out (set (map second (specs-of db)))))
   :num-tests 200})

;; THEOREM: touched files are exactly the files the ops carry.
(hst/deftrifecta-from-schema touched-files-match-the-ops
  #'patch-db/touched-files
  {:in  GenDb
   :out (cio/out #'patch-db/touched-files)
   :rel (fn [db out] (= out (set (keep #(nth % 2) (specs-of db)))))
   :num-tests 200})

;; THEOREM: summary counts agree with the op table and with patch-count.
(hst/deftrifecta-from-schema patch-summary-counts
  #'patch/patch-summary
  {:in  [:cat GenPatch]
   :out (cio/out #'patch/patch-summary)
   :rel (fn [[p] s]
          (let [specs (specs-of p)]
            (and (= (count specs) (:ops s) (patch/patch-count p))
                 (= (count (filter #(= :patch/delete-form (first %)) specs)) (:deletes s))
                 (= (count (filter #(= :patch/replace-form (first %)) specs)) (:replaces s))
                 (= (set (keep #(or (nth % 2) (first (clojure.string/split (second %) #"/"))) specs))
                    (:files-affected s)))))
   :num-tests 200})

(deftest select-ops-filters-tx-data-in-order
  (let [specs [[:patch/delete-form "a.b/f" nil]
               [:patch/replace-form "a.b/g" "src/a/b.clj"]
               [:patch/delete-form "c.d/h" "src/c/d.clj"]]
        db    (patch-db/patch-db (build specs))]
    (is (= ["a.b/f" "c.d/h"]
           (mapv :carto.op/qn (patch-db/select-ops db {:carto.op/variant :patch/delete-form}))))
    (is (= 3 (count (patch-db/select-ops db {:carto.op/variant #{:patch/delete-form :patch/replace-form}}))))
    (is (= ["a.b/g"] (mapv :carto.op/qn (patch-db/ops-of-variant db :patch/replace-form))))
    (is (= [] (patch-db/ops-of-variant db :patch/add-require)))))

(deftest matches-keeps-keyword-selectors-as-equality
  (is (true? (patch-db/matches? {:carto.op/variant :patch/delete-form}
                                {:carto.op/variant :patch/delete-form})))
  (is (false? (patch-db/matches? {:carto.op/variant :patch/delete-form}
                                 {:carto.op/variant :patch/replace-form})))
  (is (true? (patch-db/matches? {:carto.op/qn string?} {:carto.op/qn "a/b"})))
  (is (false? (patch-db/matches? {:carto.op/qn string?} {}))))

(deftest render-preview-warns-on-large-patches
  (let [big (apply patch/concat-patch
                   (for [i (range 21)] (patch/carto-patch :patch/delete-form {:qn (str "a/f" i)})))]
    (is (= ["Large patch: 21 operations"] (:warnings (patch/render-preview big))))
    (is (= [] (:warnings (patch/render-preview (patch/carto-patch :patch/delete-form {:qn "a/b"})))))))
