;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.cljel-edges-fixture-test
  "Call edges between cljel forms, read off fixture .cljel files by the REAL
   clojure-elisp analyzer.

   Measured 2026-12-07 on hive-carto-flow-emacs/src/cljel/flow.cljel: every
   form indexed, every caller-count and callee-count 0. The bridge named
   clojure-elisp.core/preprocess-elisp-syntax, a var clojure-elisp moved to
   clojure-elisp.compile (compile.clj, commit cb58c1b, 2026-07-11), so
   resolve-cljel-analyzer answered nil and CljelAnalysisSource answered empty
   graphs on a classpath that carries the analyzer.

   No scan, no index, no KG: the analysis source is called directly on the
   fixture files, and the collector is fed its call-graph with a name->id map
   of its own."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.collectors :as collectors]
            [hive-carto.cartography.scan.edge :as edge]
            [hive-carto.cartography.scan.ports :as ports]))

(def ^:private fixture-root "test/fixtures/cljel/flowlite/src/flowlite")

(defn- fixture
  [file]
  (.getAbsolutePath (io/file fixture-root file)))

(def ^:private core-file (fixture "core.cljel"))
(def ^:private ext-file (fixture "ext.cljel"))
(def ^:private clr-file (fixture "not_elisp.cljr"))

(defn- analyze
  [file->ns]
  (ports/-analyze-cljel (adapters/->CljelAnalysisSource) file->ns))

(defn- edges
  "The call-graph as a set of [\"caller-qn\" \"callee-qn\"] strings."
  [{:keys [call-graph]}]
  (into #{}
        (map (fn [{:keys [caller-ns caller-fn callee-ns callee-fn]}]
               [(str caller-ns "/" caller-fn) (str callee-ns "/" callee-fn)]))
        call-graph))

(deftest the-bridge-resolves-against-the-analyzer-on-the-classpath
  (is (true? (adapters/analyzer-available?))
      "every clojure-elisp var the bridge names must resolve; one stale name
       turns the whole cljel edge tier off"))

(deftest defn-to-defn-edges-inside-one-file
  (let [got (edges (analyze {core-file "flowlite"}))]
    (testing "a public defn calling a private defn (flow/next-frame -> flow/move)"
      (is (contains? got ["flowlite/next-frame" "flowlite/move"]))
      (is (contains? got ["flowlite/prev-frame" "flowlite/move"])))
    (testing "a private defn calling a private defn"
      (is (contains? got ["flowlite/move" "flowlite/clamp"])))))

(deftest defn-to-defvar-and-defcustom-edges
  (let [got (edges (analyze {core-file "flowlite"}))]
    (testing "a defn reading or setting a defvar"
      (is (contains? got ["flowlite/clamp" "flowlite/flowlite--frames"]))
      (is (contains? got ["flowlite/move" "flowlite/flowlite--cursor"])))
    (testing "a defn reading a defcustom"
      (is (contains? got ["flowlite/show" "flowlite/flowlite-buffer-name"])))))

(deftest elisp-built-ins-make-no-edge
  (let [cg (:call-graph (analyze {core-file "flowlite" ext-file "flowlite-ext"}))
        callee-qns (set (map #(str (:callee-ns %) "/" (:callee-fn %)) cg))]
    (is (seq cg) "the fixture has calls between its own forms")
    (doseq [builtin ["max" "min" "length" "message" "setq" "interactive"
                     "switch-to-buffer" "get-buffer-create"]]
      (is (not-any? #(.endsWith ^String % (str "/" builtin)) callee-qns)
          (str builtin " is an elisp built-in, not a form of the project")))
    (testing "every callee is a form of one of the two fixture namespaces"
      (is (every? #{'flowlite 'flowlite-ext} (map :callee-ns cg))))))

(deftest edges-across-cljel-files-of-one-project
  (let [got (edges (analyze {core-file "flowlite" ext-file "flowlite-ext"}))]
    (testing "through a require alias (fl/next-frame)"
      (is (contains? got ["flowlite-ext/jump-forward" "flowlite/next-frame"])))
    (testing "by the elisp name the compiler emits for the sibling's form"
      (is (contains? got ["flowlite-ext/reopen" "flowlite/show"])))))

(deftest only-cljel-files-reach-the-elisp-analyzer
  (testing "a .cljr file handed in beside the .cljel files yields no edge"
    (let [cg (:call-graph (analyze {core-file "flowlite" clr-file "not-elisp"}))]
      (is (seq cg))
      (is (not-any? #(= 'not-elisp (:caller-ns %)) cg)))))

(deftest the-call-graph-becomes-graded-kg-edges
  (let [cg       (:call-graph (analyze {core-file "flowlite"}))
        name->id {"flowlite/next-frame" "id-next" "flowlite/move" "id-move"}
        es       (collectors/grade-cljel 0.9 (edge/collect-call-edges cg name->id))]
    (is (= [{:from "id-next" :to "id-move" :relation :depends-on}]
           (mapv #(select-keys % [:from :to :relation]) es)))
    (is (every? #(= :cljel-static (:source-type %)) es))))
