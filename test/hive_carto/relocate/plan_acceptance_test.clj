;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.relocate.plan-acceptance-test
  "Acceptance for `carto relocate plan` against a synthetic two-repo scenario
   (NOT a git-worktree replay). Drives the boundary with INJECTED fake ports
   (the DIP swap) so the run touches no disk: correct waves, refusal on cycle,
   unclaimed listing, and a valid manifest — with zero writes by construction."
  (:require [clojure.test :refer [deftest testing is]]
            [malli.core :as m]
            [hive-carto.relocate.core.schema :as sc]
            [hive-carto.relocate.port :as port]
            [hive-carto.cartography.handlers.relocate :as relocate]))

(def ^:private files
  {"/fake/hk/src/hk/a.clj"    "(ns hk.a (:require [hk.b :as b]))"
   "/fake/hk/src/hk/b.clj"    "(ns hk.b)"
   "/fake/hk/src/other/x.clj" "(ns other.x)"
   "/fake/hk/README.md"       "docs"})

(defn- fake-fs [clean?]
  (reify port/IRepoFs
    (-source-files [_ _repo] (vec (sort (keys files))))
    (-source-roots [_ {:keys [:repo/root]}]
      (when (= root "/fake/hk") ["src"]))          ; target is fresh -> nil (bootstrap :create)
    (-read-file [_ path] (get files path))
    (-git-clean? [_ _repo] clean?)))

(defn- fake-layering [ns-deps]
  (reify port/INsLayering
    (-ns-deps [_ _repo _ns-files] ns-deps)))

(defn- run [{:keys [ns-deps clean?]}]
  (relocate/plan-relocation
    {:from-prefix "hk" :to-prefix "hc"
     :source "/fake/hk" :source-root "/fake/hk"
     :target "/fake/hc" :target-root "/fake/hc"
     :fs       (fake-fs (if (nil? clean?) true clean?))
     :layering (fake-layering (or ns-deps {"hk.a" ["hk.b"] "hk.b" []}))}))

(deftest plan-produces-valid-manifest
  (let [m (run {})]
    (is (m/validate sc/RelocationManifest m) (pr-str (m/explain sc/RelocationManifest m)))))

(deftest plan-correct-waves-and-unclaimed
  (let [m (run {})]
    (testing "hk.* relocated; other.x + README unclaimed"
      (is (= #{"hk.a" "hk.b"} (set (map :rel/from-ns (:manifest/relocations m)))))
      (is (some #{"/fake/hk/src/other/x.clj"} (:manifest/unclaimed m)))
      (is (some #{"/fake/hk/README.md"} (:manifest/unclaimed m))))
    (testing "dependency-ordered waves, innermost first"
      (is (= [["hk.b"] ["hk.a"]] (:manifest/waves m))))
    (testing "fresh target repo bootstraps :create (G2)"
      (is (= :create (:manifest/bootstrap m))))
    (is (false? (:manifest/refuse? m)))))

(deftest plan-refuses-on-cycle
  (let [m (run {:ns-deps {"hk.a" ["hk.b"] "hk.b" ["hk.a"]}})]
    (is (seq (:manifest/cycles m)))
    (is (true? (:manifest/refuse? m)))))

(deftest plan-refuses-on-dirty-target
  (is (true? (:manifest/refuse? (run {:clean? false})))))

(deftest handler-returns-text-result
  (let [res (relocate/handle-relocate-plan
              {:from-prefix "hk" :to-prefix "hc"
               :source "/fake/hk" :source-root "/fake/hk"
               :target "/fake/hc" :target-root "/fake/hc"
               :fs (fake-fs true) :layering (fake-layering {"hk.a" [] "hk.b" []})})]
    (is (= "text" (:type res)))
    (is (string? (:text res))))
  (testing "missing prefix -> error result"
    (is (re-find #"from-prefix"
                 (:text (relocate/handle-relocate-plan {:to-prefix "hc"}))))))
