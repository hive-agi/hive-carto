;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.propagation.row-scope-trifecta-test
  "Schema, property and mutation checks for `written-scope`, plus the
   boundary regression it exists for: a foreign re-index in a git worktree
   counts the file's rows under the scope id the leg wrote them under."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-schemas.test :as hst]
            [hive-test.properties :refer [defprop-metamorphic]]
            [hive-carto.artisan.carto.apply.propagation :as prop]
            [hive-carto.artisan.carto.apply.propagation.row-scope :as row-scope]
            [hive-carto.cartography.lang.stub-tier :as stub]))

(def ^:private wt-path "/w/ClojureWasm/.worktrees/fr1-branch")
(def ^:private wt-id "ClojureWasm@fr1~probe")

(def ^:private cases
  [{:leg {:indexed? true :scope wt-id} :project-id wt-path}
   {:leg {:indexed? true :scope "octopus@detached-cc256d87dd0b"} :project-id "/w/octopus-wt"}
   {:leg {:indexed? true} :project-id "acme"}
   {:leg {:indexed? true :scope ""} :project-id "acme"}
   {:leg nil :project-id "acme"}
   {:leg {:strategy :none :reason :unresolvable-scope} :project-id nil}])

(def ^:private Case (into [:enum] cases))

(defn- law
  "The leg's non-blank :scope wins; without one the caller's project-id."
  [{:keys [leg project-id]} out]
  (let [s (:scope leg)]
    (if (and (string? s) (not= "" s)) (= s out) (= project-id out))))

(hst/deftrifecta-from-schema written-scope-contract
  #'row-scope/written-scope
  {:in Case
   :out [:maybe :string]
   :rel law
   :contract true
   :num-tests 60
   :seed 0
   :n-cases 6})

(defn- rename-caller [c] (assoc c :project-id "/somewhere/else"))

(defn- leg-scope-unmoved?
  "Renaming the caller's path never moves a count the leg already scoped."
  [before after]
  (or (= before "acme") (nil? before) (= before after)))

(defprop-metamorphic the-leg-scope-is-independent-of-the-caller-path
  row-scope/written-scope
  rename-caller
  leg-scope-unmoved?
  (gen/elements cases)
  {:num-tests 60})

(deftest a-worktree-reindex-counts-rows-under-the-scope-it-wrote
  ;; Measured 2026-10-08 on staging: the leg wrote 3 rows under
  ;; ClojureWasm@fr1~probe; counted under the worktree PATH it found none and
  ;; reported "immediate reindex failed" for a write that had landed.
  (with-redefs [hive-carto.cartography.lang.tier/any-tier?     (constantly true)
                hive-carto.cartography.lang.tier/tier-for-path (fn [_] (stub/toy-tier))
                hive-carto.cartography.scan.polyglot.tier-analyzer/indexes? (constantly true)
                hive-carto.cartography.config/resolve-scope-or-pwd (constantly wt-path)]
    (let [asked  (atom nil)
          result (prop/index-file-now!
                  {:file     (str wt-path "/build.zig")
                   :scope    wt-path
                   :scan-fn  (fn [_] {:strategy :cold :indexed? true :scope wt-id
                                      :report {:provider :toy :files 1 :forms 3 :entries 3}})
                   :count-fn (fn [_file pid] (reset! asked pid) (if (= pid wt-id) 3 0))})]
      (testing "the count asked the scope the leg wrote under"
        (is (= wt-id @asked)))
      (testing "and the write is reported indexed"
        (is (true? (:ok? result)))
        (is (= 3 (:forms-indexed result)))
        (is (nil? (:error result)))))))
