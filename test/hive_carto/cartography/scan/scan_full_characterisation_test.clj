;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.scan-full-characterisation-test
  "Characterisation of `scan/scan-project-full!` on literal fixture projects:
   the exact result map, the indexed fixture qns and the stored edge set, on
   the kondo-primary route, the forced source-only route and the no-sources
   early return."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.walk :as walk]
            [hive-contracts.registry :as contracts]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]))

(def ^:private fixture-tree
  "A protocol, an aliased caller, a cljc helper and an edn config.

   deps.edn pins Clojure. The scan indexes the defmacro forms of the
   fixture's resolved dependency classpath (`clojure -Spath`), so an unpinned
   fixture follows the installed CLI's default Clojure and :snippets drifts
   between machines (1.13.0-alpha10 locally gave one macro more than CI)."
  {"deps.edn"          "{:paths [\"src\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
   "src/a/proto.clj"   "(ns a.proto)\n(defprotocol P\n  (m [this]))\n"
   "src/a/user.clj"    (str "(ns a.user (:require [a.proto :as p] [a.util :as u]))\n"
                            "(defn use-m [x] (p/m x))\n"
                            "(defn twice [x] (u/inc2 (use-m x)))\n")
   "src/a/util.cljc"   "(ns a.util)\n(defn inc2 [n] (+ 2 n))\n"
   "resources/cfg.edn" "{:handler a.user/use-m}\n"})

(def ^:private no-sources-tree
  "A project with no Clojure source on disk."
  {"deps.edn" "{:paths [\"src\"]}\n" "src/notes.txt" "none\n"})

(defn- without-code-intel
  "Call `f` with no ICodeIntel provider registered; restores the prior one."
  [f]
  (let [prior (when (contracts/registered? :ICodeIntel)
                (contracts/provider :ICodeIntel))]
    (contracts/unregister! :ICodeIntel)
    (try (f)
         (finally (when prior (contracts/register! :ICodeIntel prior))))))

(defn- recording-indexer
  "An IEntryIndexer that records every chunk into `sink` and persists nothing."
  [sink]
  (reify ports/IEntryIndexer
    (-index-chunk! [_ chunk] (swap! sink into chunk) nil)))

(defn- normalize
  "Replace every occurrence of `root` in strings of `x` with \"<root>\"."
  [root x]
  (walk/postwalk #(if (string? %) (str/replace % root "<root>") %) x))

(defn- fixture-qn-tags
  "Sorted qn tags of entries minted from the fixture namespaces."
  [entries]
  (sort (for [e entries, t (:tags e) :when (str/starts-with? t "qn:a.")] t)))

(defn- named-edges
  "The stored [from to relation] edges with entry ids replaced by qns."
  [entries edges]
  (let [names (into {} (for [e entries, t (:tags e) :when (str/starts-with? t "qn:")]
                         [(:id e) (subs t 3)]))]
    (set (map (fn [[from to rel]] [(get names from from) (get names to to) rel]) edges))))

(defn characterise
  "Scan `tree` with `params` merged into the scan input. Returns
   {:status :error :result :qns :edges} normalized against the sandbox root."
  [tree params]
  (let [indexed (atom [])
        out     (without-code-intel
                 #(sandbox/run!
                   {:tree tree}
                   (fn [{:keys [root]}]
                     (let [res   (binding [scan/*scan-entry-indexer* (recording-indexer indexed)]
                                   (scan/scan-project-full! (assoc params :scope root)))
                           edges (slots/query :carto
                                              '[:find ?from ?to ?rel
                                                :where [?e :kg-edge/from ?from]
                                                [?e :kg-edge/to ?to]
                                                [?e :kg-edge/relation ?rel]])]
                       (normalize root {:result res
                                        :edges  (named-edges @indexed edges)})))))]
    (assoc (:value out)
           :status (:status out)
           :error  (:error out)
           :qns    (fixture-qn-tags @indexed))))

(def ^:private forced-lsp
  "Scan params that force the timeboxed LSP route, which degrades here."
  {:ports {:lsp-data-fn #(scan/resolve-lsp-data-timeboxed %)}})

(def ^:private routes
  "Route name -> [tree scan-params]."
  {:kondo-primary [fixture-tree {}]
   :source-only   [fixture-tree forced-lsp]
   :no-sources    [no-sources-tree forced-lsp]})

(def ^:private edge-classes
  #{:call-edges :proto-edges :edn-edges :render-edges :macroexp-edges :schema-edges})

(def ^:private fixture-edges
  #{["a.user/twice" "a.user/use-m" :depends-on]
    ["a.proto/P" "a.proto/m" :contains]
    ["a.user/use-m" "a.proto/m" :depends-on]
    ["a.user/twice" "a.util/inc2" :depends-on]})

(def ^:private fixture-qns
  ["qn:a.proto/P" "qn:a.proto/m" "qn:a.proto/ns" "qn:a.user/ns"
   "qn:a.user/twice" "qn:a.user/use-m" "qn:a.util/inc2" "qn:a.util/ns"])

(def ^:private full-result
  "Result keys shared by both fixture routes."
  {:call-edges 3 :deleted-edges-retracted 0 :deleted-files 0 :deleted-retracted 0
   :edge-classes edge-classes :edges 49 :edn-edges 0 :errors [] :files 5
   :hashes 5 :hashes-withheld 0 :kondo-union {:status :ok} :macroexp-edges 0
   :needs-rescan false :orphan-files 0 :proto-edges 1 :reconciled 0
   :render-edges 0 :schema-edges 0 :snippets 139 :snippets-reconciled 0
   :snippets-unlanded 0})

(def ^:private provider-unavailable
  {:error :contracts/provider-unavailable
   :message "No provider registered for ICodeIntel; running degraded."})

(def ^:private degraded-warning
  (str "Analysis failed for <root>: No provider registered for ICodeIntel; "
       "running degraded. — indexed source-only: LSP call graph unavailable; "
       "kondo call edges may still be indexed"))

(def ^:private expected
  "Captured before the scan-project-full! decomposition."
  {:kondo-primary {:result (assoc full-result
                                  :analysis-source :kondo-primary
                                  :warnings [])
                   :edges  fixture-edges
                   :qns    fixture-qns}
   :source-only   {:result (assoc full-result
                                  :analysis-failure provider-unavailable
                                  :degraded :source-only
                                  :warnings [degraded-warning])
                   :edges  fixture-edges
                   :qns    fixture-qns}
   :no-sources    {:result {:snippets 0 :edges 0 :files 0
                            :analysis-failure provider-unavailable
                            :errors [:contracts/provider-unavailable]
                            :warnings [degraded-warning
                                       "degraded scan: no .clj sources found on disk"]
                            :kondo-union {:status :ok}}
                   :edges  #{}
                   :qns    []}})

(deftest scan-project-full-characterisation
  (doseq [[route [tree params]] routes]
    (testing (str route)
      (let [{:keys [status error] :as got} (characterise tree params)]
        (is (= :ok status) (pr-str error))
        (is (= (get expected route) (dissoc got :status :error))
            (pr-str (dissoc got :status :error)))))))
