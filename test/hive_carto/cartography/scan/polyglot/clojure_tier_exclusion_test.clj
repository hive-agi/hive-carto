;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.polyglot.clojure-tier-exclusion-test
  "Contract for the polyglot tier declining files the Clojure tier owns.

   tree-sitter ships a Clojure grammar, so the polyglot engine analyzes .cljs
   happily. Its copy is wrong in four ways at once - namespace derived from the
   PATH rather than the ns form, form-type flattened to \"function\", `^:private`
   read as part of the name, and those forms reported public - and it lands
   BESIDE the Clojure tier's correct copy, so every ClojureScript form exists
   twice on the carto-first read path.

   Measured on scope hive-store before the fix: `carto search :ns-pattern
   \"ui.src*\"` returned 15/15 polluted rows, e.g.
   `ui.src.hive_store_ui.auth/^:private refresh-key`, type \"function\",
   visibility \"public\", file `ui/src/hive_store_ui/auth.cljs` (relative, where
   the Clojure tier stores absolute)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.fs.source-exts :as sx]
            [hive-carto.cartography.baseline.polyglot :as bp]
            [hive-carto.cartography.scan.polyglot.promote :as promote]
            [hive-carto.cartography.scan.tier :as tier]))

;; ---------------------------------------------------------------------------
;; The single definition, and its one projection
;; ---------------------------------------------------------------------------

(deftest the-baseline-copy-is-a-projection-not-a-copy
  (testing "two hand-maintained sets is how the tiers came to disagree"
    (is (identical? tier/clojure-tier-exts bp/clojure-exts))))

(deftest the-tier-set-is-the-registry-and-not-a-transcription-of-it
  (testing "carto indexes exactly the dialect registry's tracked extensions, so
            the tier that must not claim them is that same set, derived"
    (is (identical? sx/tracked-source-exts-bare tier/clojure-tier-exts))))

(deftest every-clojure-dialect-the-engine-could-claim-is-owned
  ;; The universe is the REGISTRY, not a list retyped here. A hand-written
  ;; universe can only ever gate the dialects whoever wrote it remembered:
  ;; this list used to read ["clj" "cljs" "cljc" "cljd" "cljr" "cljel" "edn"
  ;; "bb"], and .lpy, .cljrs and .cljw were registered, tracked, and silently
  ;; double-indexed the whole time it was green.
  (let [universe sx/tracked-source-exts-bare]
    (testing "non-vacuous: an empty universe would pass every assertion below"
      (is (<= 10 (count universe))))
    (doseq [ext universe]
      (is (contains? tier/clojure-tier-exts ext) (str "missing: " ext)))))

(deftest an-untracked-clojure-family-dialect-is-left-to-the-polyglot-tier
  (testing "phel is Clojure-family but PHP-hosted and NOT carto-tracked, so the
            foreign tier is exactly where it should land"
    (is (not (contains? tier/clojure-tier-exts "phel")))
    (is (false? (tier/clojure-tier-file? "src/core.phel")))))

;; ---------------------------------------------------------------------------
;; The predicate
;; ---------------------------------------------------------------------------

(deftest clojure-tier-files-are-recognised
  (testing "the dialect that actually caused the duplication"
    (is (true? (tier/clojure-tier-file? "ui/src/hive_store_ui/subs.cljs"))))
  (testing "the ClojureDart corpus this dialect was added against"
    (is (true? (tier/clojure-tier-file? "src/portal/app/ui/inicio.cljd"))))
  (doseq [p ["a.clj" "a.cljc" "a.cljd" "a.cljr" "a.cljel" "deps.edn" "x.bb"
             "a.lpy" "a.cljrs" "a.cljw" "/abs/path/to/core.clj"]]
    (is (true? (tier/clojure-tier-file? p)) p)))

(deftest genuinely-foreign-files-are-not-claimed
  (doseq [p ["main.go" "lib.rs" "app.py" "index.ts" "Main.java" "a.cljsx"
             "notclj" "x.CLJ"]]
    (is (false? (tier/clojure-tier-file? p)) p)))

(deftest the-predicate-refuses-to-guess
  (testing "no extension, blank or nil is NOT claimed - an unclaimed file goes
            to the polyglot tier, which is what it is for"
    (doseq [p [nil "" "   " "Makefile" "/a/b/c" "." ".."]]
      (is (false? (tier/clojure-tier-file? p)) (pr-str p))))
  (testing "a dotfile with no extension is not claimed by its leading dot"
    (is (false? (tier/clojure-tier-file? ".gitignore")))))

;; ---------------------------------------------------------------------------
;; The promoter refusal
;; ---------------------------------------------------------------------------

(def ^:private spec
  {:node        {:name "name" :file "file" :label "label"
                 :line "line" :exported "exported"}
   :label->kind {"Function" :function}})

(defn- row [file] {"name" "balance-card" "file" file
                   "label" "Function" "line" 11 "exported" true})

(deftest a-cljs-row-is-refused
  (testing "this is the row that produced ui.src.hive_store_ui.views.dashboard/balance-card"
    (is (nil? (promote/row->form spec "/root"
                                 (row "/root/ui/src/hive_store_ui/views/dashboard.cljs"))))))

(deftest every-clojure-dialect-row-is-refused
  (doseq [ext sx/tracked-source-exts-bare]
    (is (nil? (promote/row->form spec "/root" (row (str "/root/a." ext))))
        (str "promoted a ." ext " row"))))

(deftest a-foreign-row-is-still-promoted
  (testing "POSITIVE control - the refusal must not disable the polyglot tier"
    (let [f (promote/row->form spec "/root" (row "/root/pkg/handler.go"))]
      (is (some? f))
      (is (= "balance-card" (:name f)))
      (is (= :function (:kind f)))
      (is (= "pkg/handler.go" (:file f))))))

(deftest the-refusal-discriminates
  (testing "so it cannot be satisfied by refusing everything"
    (is (nil?  (promote/row->form spec "/root" (row "/root/a.cljs"))))
    (is (some? (promote/row->form spec "/root" (row "/root/a.go"))))))

(deftest a-fileless-row-is-unaffected
  (testing "a row with no file was never a Clojure-tier file, and the guard
            must not start refusing rows whose kind legitimately has none"
    (is (false? (tier/clojure-tier-file? nil))
        "the guard sees a blank file and declines to claim it")))
