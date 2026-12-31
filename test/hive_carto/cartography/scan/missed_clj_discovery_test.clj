;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.missed-clj-discovery-test
  "CARTO-SCAN-EXTERNAL: .clj/.cljc/.cljs files absent from the LSP sidecar's
   cache-lagged var-defs (externally created: git pull, raw editor) must still
   be discovered by scan-files! through the off-disk outline path.

   Unit: discovery/discover-missed-clj. Integration: scan-files! over a real
   on-disk file with an empty-var-defs LSP seam.

   Kanban: 20260713133030-5b223d50 (dup 20260710135854-6439e904)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.adapters :as adapters]
            [hive-carto.cartography.scan.discovery :as discovery]
            [hive-test.sandbox :as sb]
            [hive-shape.fs.source-exts :as ext])
  (:import))

;; ============================================================================
;; Unit — the discovery lever
;; ============================================================================

(deftest discover-missed-clj-picks-up-lsp-dropped-files
  (let [r (discovery/discover-missed-clj
           {:candidates ["/p/src/a.clj" "/p/src/b.cljc" "/p/src/c.cljs"]
            :existing-file-ns {}
            :exists-fn (constantly true)
            :clj-ns-fn (fn [f] (str "ns-of-" f))})]
    (is (= 3 (count r)))
    (is (= "ns-of-/p/src/a.clj" (get r "/p/src/a.clj")))))

(deftest discover-missed-clj-keeps-every-analyzer-surfaced-dialect
  ;; The universe is the REGISTRY's analyzer half, not a list spelled here, so
  ;; a consumer that re-spells it fails rather than silently dropping a
  ;; dialect. Measured 2026-09-14: a literal `#"\.clj[cs]?$"` here dropped
  ;; .cljd, which the fs-walk half also excludes by construction — leaving
  ;; ClojureDart indexed by nothing at all.
  (let [candidates (mapv #(str "/p/src/a" %) ext/lsp-source-exts)
        r (discovery/discover-missed-clj
           {:candidates candidates
            :existing-file-ns {}
            :exists-fn (constantly true)
            :clj-ns-fn (fn [f] (str "ns-of-" f))})]
    (testing "every extension the analyzer surfaces survives the filter"
      (is (= (set candidates) (set (keys r)))))
    (testing "the fs-walk half is left to the fs-walk tier"
      (doseq [e ext/fs-walked-source-exts]
        (testing e
          (is (empty? (discovery/discover-missed-clj
                       {:candidates [(str "/p/src/a" e)]
                        :existing-file-ns {}
                        :exists-fn (constantly true)
                        :clj-ns-fn (fn [f] (str "ns-of-" f))}))))))))

(deftest discover-missed-clj-skips-lsp-known-files
  (is (= {} (discovery/discover-missed-clj
             {:candidates ["/p/src/a.clj"]
              :existing-file-ns {"/p/src/a.clj" "a"}
              :exists-fn (constantly true)
              :clj-ns-fn (fn [_] "a")}))))

(deftest discover-missed-clj-skips-non-clj-extensions
  (is (= {} (discovery/discover-missed-clj
             {:candidates ["/p/x.edn" "/p/y.cljel" "/p/z.txt"]
              :existing-file-ns {}
              :exists-fn (constantly true)
              :clj-ns-fn (fn [_] "nope")}))))

(deftest discover-missed-clj-skips-deleted-and-ns-less
  (testing "exists-fn guards deleted paths"
    (is (= {} (discovery/discover-missed-clj
               {:candidates ["/gone.clj"]
                :existing-file-ns {}
                :exists-fn (constantly false)
                :clj-ns-fn (fn [_] "ghost")}))))
  (testing "nil from clj-ns-fn drops the candidate"
    (is (= {} (discovery/discover-missed-clj
               {:candidates ["/p/a.clj"]
                :existing-file-ns {}
                :exists-fn (constantly true)
                :clj-ns-fn (constantly nil)})))))

(deftest clj-by-file-skips-stale-lsp-path-before-parser-dispatch
  (let [present "/p/src/present.clj"
        deleted "/p/test/golden/after/src/missing.clj"
        grouped (discovery/clj-by-file
                 {:var-defs [{:ns 'fixture.present :name 'ok :file present}
                             {:ns 'fixture.missing :name 'ghost :file deleted}]
                  :remap identity
                  :uri->path identity
                  :exists-fn #(= present %)})]
    (is (= #{present} (set (keys grouped))))
    (is (nil? (get grouped deleted))
        "A stale sidecar candidate never reaches the parser pool.")))

;; ============================================================================
;; Integration — scan-files! indexes a file the LSP never surfaced
;; ============================================================================

(defn- empty-lsp-ports
  "Seam bundle simulating a cache-lagged sidecar: LSP reports NO var-defs for
   the project; collected entry qns land in `entries*`."
  [entries*]
  {:lsp-data-fn         (fn [_] {:call-graph [] :var-defs []})
   :remap-fn            (fn [_ _ _] identity)
   :outline-provider    (adapters/->StructuralOutlineProvider @#'scan/get-outline)
   :embed-fn            (fn [entries _pid] (swap! entries* into (keys entries)) {})
   :edge-writer-fn      (fn [_ _] 0)
   :snippet-resolver-fn (fn [_ _] {})})

(deftest scan-files!-indexes-lsp-dropped-file
  (sb/with-sandbox [s {"src/scratch/fresh.clj"
                       "(ns scratch.fresh)\n\n(defn hello \"greets\" [] :hi)\n"}
                    {:prefix "carto-missed"}]
    (let [entries* (atom [])
          result   (with-redefs [scan/sync-source-paths! (fn [& _] nil)]
                     (scan/scan-files! {:scope (:dir s)
                                        :files [((:file s) "src/scratch/fresh.clj")]
                                        :ports (empty-lsp-ports entries*)}))]
      (testing "the on-disk file is counted despite absent LSP var-defs"
        (is (= 1 (:updated-files result))))
      (testing "its forms are collected through the off-disk outline"
        (is (some #(re-find #"scratch\.fresh/hello" (str %)) @entries*)
            (str "collected qns: " (pr-str @entries*)))))))

(deftest scan-files!-still-skips-deleted-files
  (sb/with-sandbox [s {"src/scratch/fresh.clj"
                       "(ns scratch.fresh)\n\n(defn hello \"greets\" [] :hi)\n"}
                    {:prefix "carto-missed"}]
    (let [entries* (atom [])
          ghost    ((:file s) "src/scratch/ghost.clj")
          result   (with-redefs [scan/sync-source-paths! (fn [& _] nil)]
                     (scan/scan-files! {:scope (:dir s) :files [ghost]
                                        :ports (empty-lsp-ports entries*)}))]
      (is (= 0 (:updated-files result)))
      (is (empty? @entries*)))))
