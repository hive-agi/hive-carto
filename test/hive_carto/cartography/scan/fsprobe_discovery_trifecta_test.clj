;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.fsprobe-discovery-trifecta-test
  "Trifecta contract for the source-discovery seam:
   `FsProbe/-list-source-files`, the IFileProbe port added so carto scan can
   fs-walk source files the clojure-lsp var-def path never surfaces — the
   change that made .cljel indexable (CARTO-CLJEL Part 1).

   DIP: the test drives the port method through its record adapter, so it
   guards the SEAM `scan-project!` depends on, not an implementation detail.
   ISP: only the narrow list-sources capability is exercised.

   Facets (over a temp fixture tree of src/ + test/ roots holding nested
   .cljel / .clj / .cljs sources plus a non-source noise file):
     - Golden   : per ext-set, the SORTED root-relative paths discovered
                  (machine-independent projection).
     - Property : soundness — any source ext subset yields a sorted, distinct
                  subset of the real fixture sources, never a directory.
     - Mutation : ext-blind / empty / non-recursive impls each disagree."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.adapters :as adapters]))

(def ^:private fixture-files
  "Root-relative fixture layout: source files across nested src/ + test/ roots,
   plus a non-source noise file that source-ext discovery must never return."
  ["src/a.clj"
   "src/pkg/b.cljel"
   "src/pkg/deep/c.cljel"
   "src/d.cljs"
   "test/e.cljel"
   "src/notes.md"])

(def ^:private source-rels
  "The subset of `fixture-files` that are tracked source (never notes.md)."
  #{"src/a.clj" "src/pkg/b.cljel" "src/pkg/deep/c.cljel" "src/d.cljs" "test/e.cljel"})

(def ^:private fixture-root
  "Lazily materialise a clean fixture tree under java.io.tmpdir; return its path.
   Idempotent: wipes any prior tree so a stale run can't pollute discovery."
  (delay
    (let [root (io/file (System/getProperty "java.io.tmpdir")
                        "hive-knowledge-fsprobe-discovery-fixture")]
      (when (.exists root)
        (run! #(.delete ^java.io.File %) (reverse (file-seq root))))
      (doseq [rel fixture-files]
        (let [f (io/file root rel)]
          (io/make-parents f)
          (spit f ";; fixture\n")))
      (.getPath root))))

(defn discover-rel
  "Discovery seam under test. Lists source files of the given `exts` (a set of
   dotted extensions) under the fixture root via the real IFileProbe adapter,
   projected to SORTED root-relative paths for a portable snapshot."
  [exts]
  (let [root @fixture-root]
    (->> (ports/-list-source-files (adapters/->FsProbe) root exts)
         (map #(str/replace (str %) (str root "/") ""))
         sort
         vec)))

(defn- sound?
  "Soundness invariant of the output alone: a sorted, distinct vector drawn
   only from real fixture sources (never the noise file, never a directory)."
  [paths]
  (and (vector? paths)
       (= paths (vec (sort paths)))
       (= (count paths) (count (set paths)))
       (every? source-rels paths)))

(def ^:private gen-ext-set
  "A subset of SOURCE extensions (excludes the .md noise ext so the soundness
   pred — which only sees output — can assert output ⊆ real sources)."
  (gen/fmap set
            (gen/vector (gen/elements [".clj" ".cljs" ".cljc" ".cljel" ".zzz"]) 0 4)))

(deftrifecta fsprobe-cljel-discovery
  hive-carto.cartography.scan.fsprobe-discovery-trifecta-test/discover-rel
  {:golden-path "test/golden/cartography/scan/fsprobe-discovery.edn"
   :cases
   {:cljel #{".cljel"}
    :clj   #{".clj"}
    :cljs  #{".cljs"}
    :both  #{".clj" ".cljel"}
    :md    #{".md"}
    :none  #{".zzz"}}
   :gen           gen-ext-set
   :pred          sound?
   :property-type :pred
   :num-tests     100
   :mutations
   [["ext-blind"    (fn [_exts] (discover-rel #{".clj" ".cljs" ".cljel" ".md"}))]
    ["empty-always" (fn [_exts] [])]
    ["drop-nested"  (fn [exts] (filterv #(not (str/includes? % "/pkg/")) (discover-rel exts)))]]})
