;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.multi-search-exact-trifecta-test
  "Trifecta for CARTO-SEARCH-EXACT.

   Subject: the pure routing of an identifier-shaped :query. `derive-modes`
   adds the :tag leg next to :semantic, `exact-query-name` names the form the
   tag leg matches exactly, and `score-hit` ranks the exact-name hit above an
   embedding-only neighbour."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.multi-search :as ms]))

(defn route-query
  "Dispatch a query string to {:modes :exact-name}."
  [query]
  {:modes      (ms/derive-modes {:query query})
   :exact-name (ms/exact-query-name query)})

(def ^:private cases
  {:bang-ident     "scan-files!"
   :camel          "StructuralOutlineProvider"
   :qualified      "hive-carto.cartography.scan/scan-files!"
   :kebab          "derive-ns-from-file-path"
   :prose          "how does scan work"
   :plain-word     "scan"
   :question       "where is scan-files! defined?"
   :regex-slashes  "/scan-.*/"
   :blank          "   "})

(def ^:private gen-query
  (gen/one-of
   [(gen/elements ["scan-files!" "a/b" "fooBar" "x.y" "how does it work" "word" ""])
    gen/string-alphanumeric
    (gen/fmap (fn [[a b]] (str a "-" b))
              (gen/tuple gen/string-alphanumeric gen/string-alphanumeric))]))

(defn- tag-iff-exact?
  "Property predicate (receives OUTPUT): :tag runs on a non-blank query
   exactly when an exact name was derived, and :semantic always comes first."
  [{:keys [modes exact-name]}]
  (or (= [:tag] modes)
      (and (= :semantic (first modes))
           (= (boolean exact-name) (boolean (some #{:tag} modes))))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta search-exact-routing-contract
  hive-carto.cartography.multi-search-exact-trifecta-test/route-query
  {:golden-path   "test/golden/multi-search/search-exact-routing.edn"
   :cases         cases
   :gen           gen-query
   :pred          tag-iff-exact?
   :property-type :pred
   :num-tests     100
   :mutations
   [["never-tag"   (fn [q] {:modes (if (seq (str q)) [:semantic] [:tag]) :exact-name nil})]
    ["always-tag"  (fn [q] {:modes [:semantic :tag] :exact-name q})]
    ["keep-ns"     (fn [q] {:modes [:semantic :tag] :exact-name (str "ns/" q)})]]})

(deftest exact-name-hit-outranks-embedding-neighbour
  (let [hits    [{:qn "a/scan-sandbox!" :name "scan-sandbox!" :scope "s"
                  :sources #{:embedding} :embedding-score 0.99}
                 {:qn "b/scan-files!" :name "scan-files!" :scope "s"
                  :sources #{:tag}}]
        ranked  (ms/rank-merged (ms/mark-exact-names hits "scan-files!") nil 10)]
    (is (= "b/scan-files!" (:qn (first ranked))))
    (is (= hits (ms/mark-exact-names hits nil)))))
