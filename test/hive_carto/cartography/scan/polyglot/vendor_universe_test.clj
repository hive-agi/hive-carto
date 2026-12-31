;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.vendor-universe-test
  "A language tier reads its module through its own build, which resolves
   vendored trees the repository git-ignores (ClojureWasm's `zig-pkg/`: 76k of
   85k Zig nodes). Those outlines must never reach the embed seam.

   Fixture: a throwaway git repository with `zig-pkg/` in `.gitignore`, a stub
   analyzer answering rows for a tracked and a vendored file, and stub store
   seams recording what they were handed. No engine, no Zig, no store."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.shell :as shell]
            [hive-carto.cartography.scan.polyglot.index :as index]
            [hive-carto.cartography.scan.polyglot.pipeline :as pipeline]
            [hive-carto.cartography.scan.polyglot.ports :as ports]))

(defrecord RowsAnalyzer [rows]
  ports/IPolyglotAnalyzer
  (-provider-id [_] :zig)
  (-available? [_] true)
  (-row-spec [_] {:node {:label "label" :name "name" :qn "id" :file "file" :line "line"
                         :exported "exported" :module "module"}
                  :edge {:from "from" :to "to"}
                  :label->kind {"Function" :function}
                  :default-kind nil})
  (-ensure-index! [_ _ _] {:handle "h" :indexed? true :nodes (count rows) :edges 0})
  (-nodes [_ _] rows)
  (-edges [_ _] {:rows [] :skipped []}))

(def ^:private rows
  [{"label" "Function" "name" "main" "id" "src.main/main" "file" "src/main.zig"
    "line" "1" "exported" "true" "module" "src.main"}
   {"label" "Function" "name" "alloc" "id" "zig-pkg.std.mem/alloc" "file" "zig-pkg/std/mem.zig"
    "line" "1" "exported" "true" "module" "zig-pkg.std.mem"}])

(defn- fixture-repo!
  "A git repository with one tracked Zig file and a git-ignored `zig-pkg/`."
  []
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                      "carto-zig-vendor" (make-array java.nio.file.attribute.FileAttribute 0)))
        put (fn [rel s] (let [f (java.io.File. dir ^String rel)]
                          (.mkdirs (.getParentFile f))
                          (spit f s)))]
    (put ".gitignore" "zig-pkg/\n")
    (put "src/main.zig" "pub fn main() void {}\n")
    (put "zig-pkg/std/mem.zig" "pub fn alloc() void {}\n")
    (shell/sh "git" "init" "-q" (.getPath dir))
    (.getPath dir)))

(defn- stub-deps [embedded]
  {:embed-fn       (fn [entries] (swap! embedded into (keys entries))
                     (into {} (map (fn [qn] [qn (str "id-" qn)])) (keys entries)))
   :write-edges-fn (fn [_] {:committed 0 :requested 0})})

(deftest select-universe-keeps-what-the-universe-admits
  (let [outlines [{:file "src/a.zig"} {:file "zig-pkg/b.zig"} {:file "src/a.zig"}]
        asked    (atom [])
        universe (fn [_root files] (swap! asked conj files) #{"src/a.zig"})]
    (is (= outlines (pipeline/select-universe "/r" nil outlines)) "nil admits everything")
    (is (= [{:file "src/a.zig"} {:file "src/a.zig"}]
           (pipeline/select-universe "/r" universe outlines)))
    (is (= [["src/a.zig" "zig-pkg/b.zig"]] @asked) "asked once, with distinct files")))

(deftest tracked-universe-drops-git-ignored-vendor-files
  (let [root (fixture-repo!)]
    (is (= #{"src/main.zig"}
           (index/tracked-universe root ["src/main.zig" "zig-pkg/std/mem.zig"])))
    (testing "absolute provider paths keep their own spelling"
      (is (= #{(str root "/src/main.zig")}
             (index/tracked-universe root [(str root "/src/main.zig")
                                           (str root "/zig-pkg/std/mem.zig")]))))))

(deftest a-scan-never-embeds-a-git-ignored-vendor-tree
  (let [root     (fixture-repo!)
        embedded (atom #{})
        report   (index/scan-polyglot! {:project-id  "zig-fixture"
                                        :project-dir root
                                        :analyzer    (->RowsAnalyzer rows)
                                        :deps        (stub-deps embedded)
                                        :opts        {:member-roots []}})]
    (is (= #{"src.main/main"} @embedded)
        "zig-pkg/ is git-ignored, so its declarations are never embedded")
    (is (= 1 (:files report)))
    (testing "an explicit nil universe restores the unfiltered read"
      (reset! embedded #{})
      (index/scan-polyglot! {:project-id "zig-fixture" :project-dir root
                             :analyzer (->RowsAnalyzer rows)
                             :deps (stub-deps embedded)
                             :opts {:member-roots [] :universe-fn nil}})
      (is (= #{"src.main/main" "zig-pkg.std.mem/alloc"} @embedded)))))
