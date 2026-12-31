;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.extra-paths-option-test
  "The opt-out for indexing deps.edn alias :extra-paths (test/dev roots).

   Scans widen the LSP :source-paths to the full index-root union by default
   (an earlier bug report: test code must be visible to carto). A
   project whose .hive-project.edn says `:carto {:extra-paths? false}` keeps
   the index to deps.edn :paths + its declared :carto :source-roots.

   - `extra-paths-from-chain`: pure HCR resolution, pinned by a trifecta.
   - `ensure-source-paths!`: end-to-end on a temp project, both postures."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.config :as config]
            [hive-carto.cartography.source-paths :as sp]))

(def ^:private gen-flag
  (gen/elements [true false nil :yes "no"]))

(def ^:private gen-chain
  (gen/vector (gen/fmap (fn [v] {:carto {:extra-paths? v}}) gen-flag) 0 4))

(deftrifecta extra-paths-from-chain
  hive-carto.cartography.config/extra-paths-from-chain
  {:golden-path "test/golden/cartography/extra-paths-from-chain.edn"
   :apply?      false
   :cases       {:empty          []
                 :undeclared     [{:carto {}} {}]
                 :declared-false [{:carto {:extra-paths? false}}]
                 :child-wins     [{:carto {:extra-paths? false}} {:carto {:extra-paths? true}}]
                 :child-silent   [{:carto {:extra-paths? false}} {:carto {}}]
                 :junk-ignored   [{:carto {:extra-paths? "no"}}]}
   :gen         gen-chain
   :pred        boolean?
   :mutations   [["always-false" (fn [_] false)]
                 ["ignores-chain" (fn [_] true)]]})

(defn- tmp-dir []
  (let [d (java.io.File/createTempFile "carto-extra-paths" "")]
    (.delete d)
    (.mkdirs d)
    d))

(defn- project!
  "A temp Clojure project with src/test/dev and the given .hive-project.edn."
  [project-edn]
  (let [d (tmp-dir)]
    (doseq [sub ["src" "test" "dev"]] (.mkdirs (io/file d sub)))
    (spit (io/file d "deps.edn")
          (pr-str {:paths ["src"]
                   :aliases {:test {:extra-paths ["test"]}
                             :dev  {:extra-paths ["dev"]}}}))
    (when project-edn
      (spit (io/file d ".hive-project.edn") (pr-str project-edn)))
    d))

(defn- lsp-paths [^java.io.File d]
  (set (:source-paths (edn/read-string (slurp (io/file d ".lsp" "config.edn"))))))

(deftest default-indexes-alias-extra-paths
  (testing "no :carto :extra-paths? declared -> test/dev are indexed"
    (let [d (project! {:project-id "p"})]
      (is (true? (config/carto-extra-paths? (.getAbsolutePath d))))
      (sp/ensure-source-paths! (.getAbsolutePath d))
      (is (= #{"src" "test" "dev"} (lsp-paths d))))))

(deftest opt-out-keeps-the-index-to-paths
  (testing ":carto {:extra-paths? false} -> only deps.edn :paths"
    (let [d (project! {:project-id "p" :carto {:extra-paths? false}})]
      (is (false? (config/carto-extra-paths? (.getAbsolutePath d))))
      (sp/ensure-source-paths! (.getAbsolutePath d))
      (is (= #{"src"} (lsp-paths d)))))
  (testing "declared :source-roots survive the opt-out"
    (let [d (project! {:project-id "p"
                       :carto {:extra-paths? false :source-roots ["dev"]}})]
      (sp/ensure-source-paths! (.getAbsolutePath d))
      (is (= #{"src" "dev"} (lsp-paths d)))))
  (testing "opt-out is grow-only: roots already in the config are never dropped"
    (let [d (project! {:project-id "p" :carto {:extra-paths? false}})]
      (.mkdirs (io/file d ".lsp"))
      (spit (io/file d ".lsp" "config.edn") (pr-str {:source-paths #{"src" "test"}}))
      (sp/ensure-source-paths! (.getAbsolutePath d))
      (is (= #{"src" "test"} (lsp-paths d))))))

(deftest opt-out-honours-carto-ignore
  (testing ":carto :ignore still prunes a :paths root under the opt-out"
    (let [d (project! {:project-id "p" :carto {:extra-paths? false :ignore ["src"]}})]
      (sp/ensure-source-paths! (.getAbsolutePath d))
      (is (not (contains? (lsp-paths d) "src"))))))
