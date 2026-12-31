;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-cljel-xfile-incremental-test
  "Regression (CARTO-CLJEL-XFILE-INCREMENTAL): an incremental scan-files! of a
   CHANGED .cljel that calls into an UNCHANGED .cljel must resolve the callee id
   in the SAME scan — not only at the next full scan.

   Mechanism under test: build-collectors surfaces the cljel :call-graph as
   :cljel-call-graph, and scan-files!'s ids-xform unions its caller/callee qns
   into the external-qn set handed to the snippet-resolver (alongside the LSP
   call-graph). The resolved id then lets edge/collect-call-edges mint the
   cross-file cljel :depends-on edge.

   Stratified — no live scan, LSP, GPU, or KG: the cljel analysis source is a
   `reify ICljelAnalysisSource` stub injected via the addon's own set-source!
   seam, and every scan effect is injected through scan-files!'s `:ports` DIP
   map. Only a trivial .cljel file exists on disk so discovery yields a
   non-empty fs-walked-fns set (its contents are irrelevant — the stub source
   ignores them)."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.java.io :as io]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.scan.cljel-addon :as cljel-addon]))

;; =============================================================================
;; Fixtures + stubs
;; =============================================================================

(use-fixtures :each
  (fn [t]
    (try (t)
         (finally (cljel-addon/set-source! nil)))))

(def ^:private xfile-cljel-call-graph
  "One cross-file cljel call: a.core/caller (in the CHANGED file A) ->
   b.core/callee (in an UNCHANGED file B, absent from `files`, resolvable only
   via a prior snippet index). Symbol segments mirror the real analyzer shape."
  [{:caller-ns 'a.core :caller-fn 'caller
    :callee-ns 'b.core :callee-fn 'callee}])

(defn- stub-cljel-source
  "ICljelAnalysisSource returning a fixed call-graph, ignoring the file->ns
   input (the real analyzer's IO is out of scope for this unit test)."
  [call-graph]
  (reify ports/ICljelAnalysisSource
    (-analyze-cljel [_ _file->ns]
      {:call-graph call-graph :proto-graph {:impls []}})))

(defn- stub-outline-provider
  "IOutlineProvider yielding no structural forms — entries come from the
   injected :embed-fn stub, not from parsing."
  []
  (reify ports/IOutlineProvider
    (-outline [_ _file-path] nil)))

(defn- stub-ports
  "Fully injected scan-files! seam bundle. `captured-external` records the
   external-qn set the ids-xform hands the snippet-resolver; `captured-edges`
   records every edge-seq the edge-writer receives. The snippet-resolver
   simulates a prior index of the unchanged callee only."
  [captured-external captured-edges]
  {:lsp-data-fn         (fn [_params] {:call-graph [] :var-defs []})
   :remap-fn            (fn [_pid _pdir _vds] identity)
   :call-site-usages-fn (fn [_paths] [])
   :outline-provider    (stub-outline-provider)
   :embed-fn            (fn [_entries _pid] {"a.core/caller" "id-a-caller"})
   :edge-writer-fn      (fn [edge-seq _scope]
                          (swap! captured-edges into edge-seq)
                          {:committed (count edge-seq) :requested (count edge-seq)})
   :snippet-resolver-fn (fn [external-qns _pid]
                          (reset! captured-external (set external-qns))
                          (select-keys {"b.core/callee" "id-b-callee"} external-qns))})

(defn- temp-project-with-cljel
  "Create a temp project dir containing one trivial .cljel file A and return
   {:dir <abs> :file-a <abs>}."
  []
  (let [dir    (str (java.nio.file.Files/createTempDirectory
                     "cljel-xfile"
                     (into-array java.nio.file.attribute.FileAttribute [])))
        file-a (str dir "/src/a/core.cljel")]
    (io/make-parents (io/file file-a))
    (spit file-a "(ns a.core)\n")
    {:dir dir :file-a file-a}))

;; =============================================================================
;; Test
;; =============================================================================

(deftest cljel-xfile-callee-resolves-in-one-incremental-scan
  (testing "changed .cljel -> unchanged .cljel callee qn reaches the snippet
            resolver, so its id resolves and the cross-file edge is written"
    (let [{:keys [dir file-a]} (temp-project-with-cljel)
          captured-external    (atom nil)
          captured-edges       (atom [])]
      (cljel-addon/set-source! (stub-cljel-source xfile-cljel-call-graph))
      (scan/scan-files! {:scope dir
                         :files [file-a]
                         :ports (stub-ports captured-external captured-edges)})
      (testing "the unchanged cross-file cljel callee qn is unioned into external-qns"
        (is (some? @captured-external)
            "ids-xform must have invoked the snippet-resolver")
        (is (contains? @captured-external "b.core/callee")
            "cljel callee qn (in the UNCHANGED file) must be resolved cross-file"))
      (testing "the resolved id lets the cross-file cljel :depends-on edge be written"
        (let [edge (->> @captured-edges
                        (filter #(= ["id-a-caller" "id-b-callee"]
                                    ((juxt :from :to) %)))
                        first)]
          (is (some? edge)
              "a.core/caller -> b.core/callee edge must be minted in this scan")
          (is (= :depends-on (:relation edge)))
          (is (= :cljel-static (:source-type edge))
              "cross-file cljel edge keeps its graded cljel provenance"))))))
