;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.recipes.self-exclusion-test
  "Recipe self-exclusion: a recipe run over a
   tree that holds recipe source never matches, and so never rewrites, that
   source. run-recipe filters the scanned file through the recipe's
   :exclude-paths plus the default `hive_carto/cartography/recipes/**`, before
   both the code (:scan-fn) and the data (:match) scanners."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.recipes :as handler]
            [hive-carto.cartography.recipes.core :as registry]
            ;; registers try-catch-to-hive-dsl and the EDN eq-nil-to-nil-pred
            [hive-carto.cartography.recipes.builtin]))

(def ^:private matching-src
  "One try-catch-to-hive-dsl match and one eq-nil-to-nil-pred match."
  (str "(ns demo.sample)\n"
       "(defn get-or-nil [g k]\n  (try (g k) (catch Exception _ nil)))\n"
       "(defn check [x] (= nil x))\n"))

(defn- fixture-tree!
  "<root>/src/hive_carto/cartography/recipes/sample.clj (recipe source) and
   <root>/src/demo/sample.clj (ordinary source), both holding the same matches.
   Returns {:root :recipe-file :plain-file}, absolute."
  []
  (let [root   (.toFile (java.nio.file.Files/createTempDirectory
                         "recipe-self-exclusion-"
                         (make-array java.nio.file.attribute.FileAttribute 0)))
        rdir   (doto (java.io.File. root "src/hive_carto/cartography/recipes") .mkdirs)
        pdir   (doto (java.io.File. root "src/demo") .mkdirs)
        rfile  (java.io.File. rdir "sample.clj")
        pfile  (java.io.File. pdir "sample.clj")]
    (spit rfile matching-src)
    (spit pfile matching-src)
    {:root        (.getAbsolutePath root)
     :recipe-file (.getAbsolutePath rfile)
     :plain-file  (.getAbsolutePath pfile)}))

(defn- parse-result [r]
  (some-> (:text r) (json/read-str :key-fn keyword)))

(deftest the-default-excludes-recipe-source-for-code-and-data-recipes
  (let [{:keys [recipe-file plain-file]} (fixture-tree!)]
    (doseq [recipe ["try-catch-to-hive-dsl" "eq-nil-to-nil-pred"]]
      (testing recipe
        (is (seq (registry/run-recipe recipe {:file plain-file}))
            "ordinary source still matches")
        (is (empty? (registry/run-recipe recipe {:file recipe-file}))
            "recipe source yields zero self-matches")))))

(deftest a-recipe-run-over-the-tree-reports-nothing-from-recipe-source
  (let [{:keys [root plain-file]} (fixture-tree!)
        r     (parse-result (handler/handle-recipe {:recipe "try-catch-to-hive-dsl"
                                                    :paths  [root]}))
        files (set (map :file (:results r)))]
    (is (nil? (:error r)) (pr-str r))
    (is (pos? (:matches r)))
    (is (= #{plain-file} files) "every match comes from the ordinary file")
    (is (not-any? #(str/includes? (str %) "/cartography/recipes/") files))))

(deftest a-recipe-declares-its-own-exclude-paths
  (let [{:keys [plain-file recipe-file]} (fixture-tree!)]
    (registry/register! :self-exclusion-probe
                        {:scan-fn       (fn [{:keys [file]}] [{:file file}])
                         :exclude-paths ["/src/demo/"]})
    (try
      (is (empty? (registry/run-recipe :self-exclusion-probe {:file plain-file}))
          "its own fragment excludes ordinary source")
      (is (empty? (registry/run-recipe :self-exclusion-probe {:file recipe-file}))
          "the default still applies alongside it")
      (finally (registry/unregister! :self-exclusion-probe)))))

(deftest excluded-path-matching
  (testing "fragments match anywhere in the canonical path; globs and regexes too"
    (is (registry/excluded-path? "/x/src/hive_carto/cartography/recipes/a.clj"
                                 registry/default-exclude-paths))
    (is (not (registry/excluded-path? "/x/src/app/recipes.clj"
                                      registry/default-exclude-paths)))
    (is (registry/excluded-path? "/x/gen/out.clj" ["gen/**"]))
    (is (registry/excluded-path? "/x/a_gen.clj" [#"_gen\.clj$"]))
    (is (not (registry/excluded-path? nil registry/default-exclude-paths)))))
