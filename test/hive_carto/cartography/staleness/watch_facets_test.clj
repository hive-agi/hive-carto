;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.staleness.watch-facets-test
  "hive-test facets for the watched staleness projection `staleness.watch`:
   properties over the pure path-coverage algebra (`paths-covered?`,
   `tracked-roots`) and a golden over a fixed layout. `watch-test` keeps the
   observer / probe lifecycle cases."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.cartography.staleness.watch :as w]))

(def ^:private root "/tmp/carto-watch-facets")

(def ^:private gen-rel
  (gen/elements ["src/a.clj" "src/b/c.clj" "test/t.clj" "deps.edn" "resources/r.edn" "x.clj"]))

(def ^:private gen-dirs
  (gen/vector (gen/elements (map #(str root "/" %) ["src" "test" "deps.edn" "src/b" "nope"])) 0 4))

;; PROPERTY: a watch set covers every path when it covers each one alone, and
;; adding a directory never un-covers anything.
(defspec covered-is-pointwise-and-monotone 300
  (prop/for-all [dirs gen-dirs
                 extra (gen/elements (map #(str root "/" %) ["src" "test" "resources"]))
                 rels (gen/vector gen-rel 0 5)]
    (let [paths (mapv #(str root "/" %) rels)]
      ;; empty paths / empty dirs are NEVER covered (no evidence), by design
      (and (= (w/paths-covered? dirs paths)
              (boolean (and (seq paths) (every? #(w/paths-covered? dirs [%]) paths))))
           (or (not (w/paths-covered? dirs paths))
               (w/paths-covered? (conj dirs extra) paths))))))

;; PROPERTY: the tracked roots cover every tracked path.
(defspec tracked-roots-cover-what-they-track 300
  (prop/for-all [rels (gen/vector gen-rel 0 6)]
    (let [paths (mapv #(str root "/" %) rels)]
      (or (empty? paths)
          (w/paths-covered? (vec (w/tracked-roots root paths)) paths)))))

(deftest-golden tracked-roots-of-a-fixed-layout
  "test/golden/carto/staleness-watch-tracked-roots.edn"
  (vec (sort (w/tracked-roots root (mapv #(str root "/" %)
                                         ["src/a.clj" "src/b/c.clj" "test/t.clj" "deps.edn"])))))

(deftest coverage-edges
  (is (false? (w/paths-covered? [(str root "/src")] [])) "nothing tracked proves nothing")
  (is (false? (w/paths-covered? [] [(str root "/src/a.clj")])))
  (is (true? (w/paths-covered? [(str root "/deps.edn")] [(str root "/deps.edn")])) "a watched single file covers itself")
  (is (false? (w/paths-covered? [(str root "/src")] [(str root "/srcx/a.clj")])) "a sibling with a common prefix is not covered"))
