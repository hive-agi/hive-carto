;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.vendored-edn-test
  "Vendored .edn is not an addressable carto form (CARTO-SCAN-5).

   Measured on scope `hive`: of 51,098 indexed EDN forms, 15,275 (30%) came
   from `.clj-kondo/imports/**/config.edn` — third-party lint configs for
   malli, promesa, pedestal. clj-kondo REGENERATES that tree from the
   classpath, so it is not even stable input, and nobody edits it through
   `edn-edit`. 687 such files exist across the fleet today, and they are NOT
   git-ignored — `.clj-kondo/imports/` is commonly untracked-but-not-ignored,
   and `git check-ignore` only reports what an ignore rule matches.

   The predicate has to be narrow in one direction that is easy to get wrong:
   a repo's OWN `.clj-kondo/config.edn` and its authored
   `resources/clj-kondo.exports/**` are source, not vendored."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.config :as cfg]))

(deftest the-regenerated-import-tree-is-vendored
  (testing "what clj-kondo writes for you"
    (is (cfg/vendored-edn? "/r/p/.clj-kondo/imports/io.github.x/lib/config.edn"))
    (is (cfg/vendored-edn? "/r/p/.clj-kondo/imports/malli/malli/config.edn")))
  (testing "and the pre-existing lsp skip still holds"
    (is (cfg/vendored-edn? "/r/p/.lsp/config.edn"))))

(deftest a-repos-own-config-is-NOT-vendored
  ;; The failure this guards: excluding all of `.clj-kondo` would drop the
  ;; hand-written config a caller actually wants to read and edit, and the
  ;; exported config a lib AUTHORS for its consumers.
  (testing "hand-written, sits directly under .clj-kondo"
    (is (not (cfg/vendored-edn? "/r/p/.clj-kondo/config.edn"))))
  (testing "an authored export is source — it is what the imports are COPIES of"
    (is (not (cfg/vendored-edn?
              "/r/p/resources/clj-kondo.exports/io.github.x/lib/config.edn"))))
  (testing "an ordinary directory named imports is unrelated"
    (is (not (cfg/vendored-edn? "/r/p/src/imports/config.edn")))))

(deftest the-ordinary-edn-a-caller-addresses-survives
  (doseq [p ["/r/p/deps.edn" "/r/p/bb.edn" "/r/p/.hive-project.edn"
             "/r/p/resources/tests.edn" "/r/p/version.edn"]]
    (is (not (cfg/vendored-edn? p)) (str p " must stay addressable"))))

(deftest it-is-total
  (testing "a nil or non-string path answers false rather than throwing —
            discovery must degrade open, never zero itself on one odd path"
    (is (false? (cfg/vendored-edn? nil)))
    (is (false? (cfg/vendored-edn? "")))
    (is (false? (cfg/vendored-edn? "relative/deps.edn")))))

(deftest one-definition-serves-both-discovery-paths
  ;; The full-scan walk (adapters/-list-edn-files) and the incremental path
  ;; (discovery/discover-edn) both project through this predicate. Two copies
  ;; would let a file be skipped by one and indexed by the other, which is
  ;; exactly how a node flip-flops between an incremental rescan and a full one.
  (testing "the fragment list is the single source, and names both trees"
    (is (some #{".lsp/config.edn"} cfg/vendored-edn-paths))
    (is (some #{".clj-kondo/imports/"} cfg/vendored-edn-paths)))
  (testing "a directory fragment matches at any depth; a file fragment anchors"
    (is (cfg/vendored-edn? "/a/b/c/.clj-kondo/imports/deep/nested/config.edn"))
    (is (not (cfg/vendored-edn? "/a/b/.lsp/config.edn.bak")))))

(deftest the-walk-prunes-on-a-directory-path-not-a-file-path
  ;; adapters/-list-edn-files calls this from preVisitDirectory as
  ;; (vendored-edn? (str dir "/")) — a TRAILING-SLASH path that names no file.
  ;; Every other test here passes a file path, so nothing pinned the shape the
  ;; prune actually uses: drop the trailing "/" from the fragment and the
  ;; subtree silently stops being pruned while the per-file check keeps the
  ;; result correct, so only the cost regresses and no test goes red.
  (testing "the vendored subtree is pruned, at its root and at depth"
    (is (cfg/vendored-edn? "/r/p/.clj-kondo/imports/"))
    (is (cfg/vendored-edn? "/r/p/.clj-kondo/imports/io.github.x/lib/")))
  (testing "the tree HOLDING the hand-written config must not be pruned —
            pruning .clj-kondo/ would drop .clj-kondo/config.edn with it"
    (is (not (cfg/vendored-edn? "/r/p/.clj-kondo/"))))
  (testing "ordinary directories, and the project root itself, keep walking"
    (doseq [d ["/r/p/" "/r/p/src/" "/r/p/resources/" "/r/p/test/"]]
      (is (not (cfg/vendored-edn? d)) (str d " must not be pruned")))))
