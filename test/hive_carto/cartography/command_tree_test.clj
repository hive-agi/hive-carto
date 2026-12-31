;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.command-tree-test
  "Grouping the command surface by family for help / unknown-command text.

   The load-bearing case is a head that is BOTH a bare command and a family
   prefix — `scan` and `scan-polyglot`. Grouping naively loses one of them,
   and the one it loses is the bare command a caller is most likely to want."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.string :as str]
            [hive-carto.cartography.command-resolve :as cmd]))

(def ^:private keys-sample
  ["scan" "scan-polyglot" "action_undo" "action_commit" "auto" "write-form"])

(deftest groups-by-first-segment
  (let [t (cmd/command-tree keys-sample)]
    (testing "one entry per family head, sorted"
      (is (= ["action" "auto" "scan" "write"] (vec (keys t)))))
    (testing "subcommands are collected under their head"
      (is (= #{"commit" "undo"} (set (remove nil? (get t "action"))))))
    (testing "a bare command contributes a nil tail rather than vanishing"
      (is (= [nil] (get t "auto"))))))

(deftest a-head-that-is-both-bare-and-a-prefix-keeps-both
  ;; `scan` and `scan polyglot` share the head. This is the case the card's
  ;; flat list handled by accident and a naive grouping would break.
  (let [t (cmd/command-tree ["scan" "scan-polyglot"])]
    (is (= #{nil "polyglot"} (set (get t "scan"))))
    (testing "and the rendering says so out loud"
      (is (= "scan: (bare), polyglot" (cmd/render-command-tree t))))))

(deftest rendering-is-one-line-per-family
  (let [out   (cmd/render-command-tree (cmd/command-tree keys-sample))
        lines (str/split-lines out)]
    (is (= 4 (count lines)) "one line per family head")
    (is (= "action: commit, undo" (first lines)))
    (is (some #{"auto"} lines) "a lone bare command renders as just its word")
    (is (some #{"write: form"} lines))))

(deftest the-tree-loses-no-command
  ;; Non-vacuity + the actual invariant: every canonical form must still be
  ;; reachable from the tree. A grouping that drops one is worse than the flat
  ;; list it replaced.
  (let [forms (cmd/canonical-forms keys-sample)
        t     (cmd/command-tree keys-sample)
        flat  (set (for [[head tails] t
                         tail tails]
                     (if tail (str head " " tail) head)))]
    (is (= (set forms) flat))
    (is (= (count forms) (count flat)) "no duplicates introduced")))

(deftest empty-input-is-empty-output
  (is (= {} (cmd/command-tree [])))
  (is (= "" (cmd/render-command-tree (cmd/command-tree [])))))
