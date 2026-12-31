;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.semantic-hit-location-test
  "Semantic hits are locatable: `file`/`line` come from the row's own tags
   instead of being hardcoded nil, and a
   row whose stored path exists nowhere on this host is dropped."
  (:require [clojure.test :refer [deftest is]]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.path-anchor :as pa]
            [hive-carto.cartography.semantic-grep :as sg]))

(def ^:private row
  {:entry-id "e1" :score 0.9 :content "(defn f [])"
   :tags ["carto" "ns:a.b" "form:defn" "vis:public" "qn:a.b/f"
          "file:/r/proj/src/a/b.clj" "line:12"]})

(deftest semantic-hit-carries-file-and-line
  (let [hit (sg/entry->hit row)]
    (is (= "/r/proj/src/a/b.clj" (:file hit)))
    (is (= 12 (:line hit)))
    (let [mh (ms/semantic-hit->hit "proj" hit)]
      (is (= "/r/proj/src/a/b.clj" (:file mh)))
      (is (= 12 (:line mh))))))

(deftest unanchored-rows-are-dropped
  (is (= ["a.b/f"]
         (map :qn (sg/rows->hits {} [row
                                     (update row :tags conj pa/unanchored-tag)])))))
