;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.keystone-in-scope-trifecta-test
  "Keystone reports only the scope's OWN forms.

   Measured on acme-smells: `clojure.core/let` ranked #1 with confidence 1.0
   and `:file nil`, above the real in-scope hub. `in-scope-rows` drops every
   row without a source file before scoring; the call-edge graph is still
   built from every row, so the centrality of what remains is unchanged."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.detectors.keystone :as keystone]))

(def ^:private gen-row
  (gen/let [qn   (gen/elements ["a/f" "a/g" "b/h" "clojure.core/let" "clojure.core/map"])
            file (gen/elements [nil "" "  " "/p/src/a.clj" "/p/src/b.clj"])]
    {:qn qn :file file :line 1}))

(deftrifecta in-scope-rows
  hive-carto.cartography.detectors.keystone/in-scope-rows
  {:golden-path "test/golden/carto/keystone-in-scope-rows.edn"
   :cases       {:empty        []
                 :all-owned    [{:qn "a/f" :file "/p/src/a.clj" :line 3}]
                 :core-dropped [{:qn "clojure.core/let" :file nil :line 4527}
                                {:qn "a/f" :file "/p/src/a.clj" :line 3}]
                 :blank-file   [{:qn "a/g" :file "" :line 9}]}
   :gen         (gen/vector gen-row 0 8)
   :pred        (fn [out] (and (vector? out) (every? (comp string? :file) out)))
   :num-tests   100
   :mutations
   [["identity"        (fn [rows] (vec rows))]
    ["keep-blank-file" (fn [rows] (filterv (comp some? :file) rows))]]})

(deftest a-core-var-never-outranks-an-owned-hub
  (let [rows  [{:qn "clojure.core/let" :file nil :line 4527}
               {:qn "a/hub" :file "/p/src/a.clj" :line 10}
               {:qn "a/x" :file "/p/src/a.clj" :line 20}
               {:qn "a/y" :file "/p/src/a.clj" :line 30}]
        edges [["a/x" "clojure.core/let"] ["a/y" "clojure.core/let"] ["a/hub" "clojure.core/let"]
               ["a/x" "a/hub"] ["a/y" "a/hub"]]
        out   (keystone/rows->candidates (keystone/in-scope-rows rows) edges {"a/hub" 2})]
    (testing "the unowned var is not reported at all"
      (is (not-any? #(= "clojure.core/let" (:qn %)) out)))
    (testing "the owned hub ranks first"
      (is (= "a/hub" (:qn (first out)))))))
