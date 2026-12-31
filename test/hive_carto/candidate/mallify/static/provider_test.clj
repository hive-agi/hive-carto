;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.provider-test
  "The static sweep reads the scope's OWN source, never clj-kondo hook files.

   A hook is Clojure syntax that clj-kondo's SCI loads with nothing but
   `clj-kondo.hooks-api` on hand, so a `(malli.core/=> ...)` installed into one
   breaks linting for the repo and for every consumer of its exports. The
   fixture is a real temp tree, so the walk itself is what is under test."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.candidate.contract-density :as density]
            [hive-carto.candidate.mallify.boundary :as boundary]
            [hive-carto.candidate.mallify.static.provider :as provider]
            [hive-carto.candidate.source-tree :as source-tree]
            [hive-dsl.result :as r]))

(def ^:private fixture
  "relative path -> source. One scope file and one hook per kondo location,
   each hook deriving the same contract the scope file does."
  {"src/a.clj"
   "(ns demo.a)\n(defn resolution [x] :applied)\n"
   ".clj-kondo/hooks/h.clj"
   "(ns hooks.h)\n(defn resolution [x] :applied)\n"
   ".clj-kondo/imports/io.github.hive-agi/hive-shape/hooks/i.clj"
   "(ns hooks.i)\n(defn resolution [x] :applied)\n"
   "resources/clj-kondo.exports/x/y/hooks/h.clj"
   "(ns x.y.hooks.h)\n(defn resolution [x] :applied)\n"})

(def ^:private hook-qns #{"hooks.h/resolution" "hooks.i/resolution" "x.y.hooks.h/resolution"})

(defn- delete-tree! [^java.io.File root]
  (doseq [^java.io.File f (reverse (file-seq root))] (.delete f)))

(defn- with-tree
  "Call `f` with the absolute path of a fresh fixture tree; always removed."
  [f]
  (let [root (.toFile (java.nio.file.Files/createTempDirectory
                       "mallify-kondo" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try
      (doseq [[rel src] fixture]
        (let [file (io/file root rel)]
          (io/make-parents file)
          (spit file src)))
      (f (.getPath root))
      (finally (delete-tree! root)))))

(defn- hook-file? [path] (source-tree/kondo-hook-path? path))

(defn- ok-plan-fn [action _ctx]
  (r/ok {:patch {:qn (:qn action)} :inverse :inverse :reversible? true :law {:ok? true}}))

(deftest kondo_hook_paths_are_recognised_by_segment
  (is (source-tree/kondo-hook-path? "/r/.clj-kondo/hooks/h.clj"))
  (is (source-tree/kondo-hook-path? "/r/.clj-kondo/imports/io.github.hive-agi/hive-shape/hooks/i.clj"))
  (is (source-tree/kondo-hook-path? "/r/resources/clj-kondo.exports/x/y/hooks/h.clj"))
  (is (not (source-tree/kondo-hook-path? "/r/src/a.clj")))
  (testing "a name that merely contains the word is not a kondo dir"
    (is (not (source-tree/kondo-hook-path? "/r/src/my.clj-kondo-tools/a.clj")))))

(deftest the_walk_visits_only_scope_source
  (with-tree
    (fn [root]
      (testing "the density walk (where mallify targets come from)"
        (is (= [(str (io/file root "src/a.clj"))] (density/clj-files root))))
      (testing "the static provider's file index"
        (let [index (provider/scope-file-index root)]
          (is (= {"demo.a/resolution" (str (io/file root "src/a.clj"))} index))
          (is (not-any? hook-file? (vals index)))))
      (testing "the derived contracts"
        (let [qns (set (map str (keys (provider/scope-contracts root))))]
          (is (contains? qns "demo.a/resolution"))
          (is (not-any? (comp #(str/starts-with? % "hooks.") str) qns))
          (is (not-any? hook-qns qns)))))))

(deftest mallify_static_plans_no_install_into_a_hook_file
  (with-tree
    (fn [root]
      (let [queue (into (:density/queue (density/abstention-map {:dirs [root]}))
                        (map (fn [q] {:density/qn q :density/provenance :none
                                      :density/file "hook.clj"}))
                        hook-qns)
            rep   (boundary/mallify! {:queue queue
                                      :evidence :static
                                      :apply? false
                                      :roots [root]
                                      :shared-jvm? false
                                      :ctx-fn (constantly {})
                                      :plan-fn ok-plan-fn})
            planned (set (map :mallify/qn (:mallify/planned rep)))]
        (testing "the scope's own function is planned"
          (is (contains? planned "demo.a/resolution")))
        (testing "no hook qn is planned, even when a caller queues one"
          (is (empty? (filter hook-qns planned))))
        (testing "and every planned row's install target is scope source"
          (is (not-any? hook-file?
                        (keep #(get-in % [:mallify/ctx :contract/target :file])
                              (:mallify/planned rep)))))))))
