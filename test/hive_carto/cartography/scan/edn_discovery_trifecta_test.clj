;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.edn-discovery-trifecta-test
  "Trifecta for FsProbe/-list-edn-files — whole-tree .edn discovery. Excludes
   hard-prune dirs (.git/target/.cpcache/node_modules), **/.lsp/config.edn,
   oversize files (byte cap), git-ignored + .hive-project.edn :carto :ignore
   paths (degrade-open). Never throws.

   Temp trees are NOT git repos, so git-check-ignore degrades open (#{}) — this
   also exercises the git-absent path."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.config :as carto-config]
            [clojure.java.shell :as sh]
            [hive-shape.parse.edn]))

(defn- tmp-tree
  "Materialise {rel-path content} into a fresh temp dir; return its abs path."
  [spec]
  (let [root (str (java.nio.file.Files/createTempDirectory
                   "edn-disc-test"
                   (into-array java.nio.file.attribute.FileAttribute [])))]
    (doseq [[rel content] spec]
      (let [f (io/file root rel)] (io/make-parents f) (spit f content)))
    root))

(defn- found-rels
  "Sorted project-relative paths returned by -list-edn-files for `root`."
  [root]
  (sort (map #(carto-config/project-rel-path root %)
             (ports/-list-edn-files (adapters/->FsProbe) root))))

;; ---------------------------------------------------------------------------
;; Unit — coverage + exclusions
;; ---------------------------------------------------------------------------

(deftest discovers-root-and-resources-edn
  (let [root (tmp-tree {"deps.edn"              "{:paths [\"src\"]}"
                        "bb.edn"                "{:tasks {}}"
                        "resources/config.edn"  "{:handler my.app/main}"
                        "src/shop/core.clj"     "(ns shop.core)"})]
    (is (= ["bb.edn" "deps.edn" "resources/config.edn"] (found-rels root)))))

(deftest prunes-vendor-and-build-dirs
  (let [root (tmp-tree {"deps.edn"                "{}"
                        "target/gen.edn"          "{}"
                        ".git/x.edn"              "{}"
                        ".cpcache/y.edn"          "{}"
                        "node_modules/pkg/n.edn"  "{}"})]
    (is (= ["deps.edn"] (found-rels root)))))

(deftest skips-lsp-config
  (testing ".lsp/config.edn is scan-written -> excluded to avoid a churn loop"
    (let [root (tmp-tree {"deps.edn" "{}" ".lsp/config.edn" "{:source-paths [\"src\"]}"})]
      (is (= ["deps.edn"] (found-rels root))))))

(deftest honors-carto-ignore
  (testing ".hive-project.edn :carto :ignore drops matching files (bare dir + glob)"
    (let [root (tmp-tree {".hive-project.edn"            "{:project-id \"t\" :carto {:ignore [\"generated\" \"**/*.gen.edn\"]}}"
                          "deps.edn"                     "{}"
                          "resources/generated/big.edn"  "{}"
                          "src/data.gen.edn"             "{}"})]
      (is (= [".hive-project.edn" "deps.edn"] (found-rels root))))))

(deftest excludes-oversize
  (testing "files above the byte cap are skipped (the data/kg-export.edn OOM guard)"
    (let [root (tmp-tree {"deps.edn" "{}" "big.edn" (apply str (repeat 2000 "x"))})]
      (with-redefs [carto-config/edn-max-bytes (constantly 500)]
        (is (= ["deps.edn"] (found-rels root)))))))

(deftest excludes-git-ignored
  (testing "git check-ignore (-z, NUL-delimited stdin/stdout) drops a tracked-but-ignored .edn"
    (let [root (tmp-tree {"deps.edn"    "{}"
                          "secret.edn"  "{:token 1}"
                          ".gitignore"  "secret.edn\n"})]
      ;; git init makes this the one facet that exercises the check-ignore path
      ;; (the others degrade-open on git-absent). check-ignore reads the working
      ;; tree + .gitignore with no commit needed, so no git user config required.
      (sh/sh "git" "-C" root "init" "-q")
      (is (= ["deps.edn"] (found-rels root))
          "secret.edn is git-ignored -> excluded; deps.edn survives"))))

(deftest never-throws-on-bad-dir
  (is (= [] (ports/-list-edn-files (adapters/->FsProbe) "/nonexistent/xyz/123")))
  (is (= [] (ports/-list-edn-files (adapters/->FsProbe) nil))))

(deftest edn-max-bytes-clamped-to-parser-cap
  (testing "operator raising edn-max-bytes past the parser char cap clamps to it"
    (is (<= (carto-config/edn-max-bytes)
            hive-shape.parse.edn/default-max-chars)
        "default byte cap sits at or under the parser char cap")
    (with-redefs [carto-config/resolved-config
                  (constantly {:edn-max-bytes (* 10 hive-shape.parse.edn/default-max-chars)})]
      (is (= hive-shape.parse.edn/default-max-chars
             (carto-config/edn-max-bytes))
          "a 10x-over override clamps down to the parser char cap"))))