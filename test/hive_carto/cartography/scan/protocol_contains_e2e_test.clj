;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.protocol-contains-e2e-test
  "[CARTO-HCR] an earlier bug report, acceptance residual. PR #117 landed
   the protocol :contains relation (:source-type :protocol-structural), but
   only its collector, schema and tier membership were tested, each against
   hand-built rows. Nothing proved that a REAL scan of REAL source puts the
   edges in the store where a Datalog query finds them.

   This drives scan/scan-project-full! over a fixture namespace declaring two
   defprotocols. Real: the file tree, clj-kondo (the var definitions, with
   :defined-by and form spans, and the call sites), the outline parser, the
   collectors, the edge projection and the datahike store. Stubbed through the
   scan's own :ports (no hive-mcp, GPU or warm pool): the parser pool (the
   outline is parsed in-process), the embedder (ids are the real deterministic
   digest/generate-entry-id), and the hash, reconcile and reap effects.

   Then the card's own query runs against the store and the method set of each
   protocol is asserted, including that the two protocols do not cross-join."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.scan.adapters :as scan-adapters]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.digest :as digest]
            [hive-carto.cartography.scan.edge :as scan-edge]
            [hive-carto.cartography.scan.kondo-data :as kondo-data]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.cartography.slots :as slots]
            [hive-carto.cartography.test-support.carto-sandbox :as sandbox]))

(def ^:private project-id "protocol-contains-e2e")

(def ^:private fixture-tree
  "One ns with two protocols, so a cross join of methods and headers would show
   as extra edges; a plain function proves non-methods are not contained."
  {"deps.edn" "{:paths [\"src\"]}\n"
   "src/fx/proto.clj"
   (str "(ns fx.proto)\n"
        "\n"
        "(defprotocol Reader\n"
        "  (read-it [this])\n"
        "  (peek-it [this n]))\n"
        "\n"
        "(defprotocol Writer\n"
        "  (write-it [this x]))\n"
        "\n"
        "(defn helper [x] x)\n")})

(defn- source-paths [root]
  (->> (file-seq (io/file root))
       (filter #(and (.isFile ^java.io.File %)
                     (.endsWith (.getName ^java.io.File %) ".clj")))
       (mapv #(.getAbsolutePath ^java.io.File %))
       sort
       vec))

(defn- outline-entries
  "What the parser pool would reply for [file ns]: the outline's forms as entries."
  [[fp ns-name]]
  (let [outline (scan-adapters/get-outline fp)]
    {:adt/variant :result/ok
     :file fp
     :entries (collect/forms->entries (:forms outline) fp ns-name)}))

(defn- scan-ports
  "Scan seams over the fixture at root. The LSP port answers from real kondo."
  [root]
  {:scope-resolver-fn (fn [_] {:project-id project-id :project-dir root})
   :lsp-data-fn (fn [_] (kondo-data/resolve-for-files {:files (source-paths root)}))
   :remap-fn (fn [_ _ _] identity)
   :call-site-usages-fn (constantly [])
   :source-path-sync (reify ports/ISourcePathSync
                       (-sync-source-paths! [_ _ _] nil))
   :dependency-entries-fn (constantly [])
   :register-grammars-fn (fn [_] nil)
   :parser-pool-fn (fn [] :inline-pool)
   :parser-submit-fn (fn [_pool files] (mapv outline-entries files))
   :parser-drain-fn identity
   :embed-fn (fn [entries pid]
               (into {} (map (fn [[qn _]] [qn (digest/generate-entry-id qn pid)])) entries))
   :edge-writer-fn (fn [edges pid]
                     (let [edges (vec edges)
                           now   (java.util.Date.)]
                       (when (seq edges)
                         (slots/transact! :carto (mapv #(scan-edge/->kg-edge-tx now pid %) edges)))
                       {:requested (count edges) :committed (count edges)}))
   :transactor-present-fn (constantly true)
   :mem-check-fn (constantly {:level :ok})
   :content-hash-fn (constantly "hash")
   :store-hashes-fn (fn [_ _] {})
   :reap-stale-files-fn (fn [_ _ _] {})
   :reconcile-fn (constantly 0)
   :reconcile-snippets-fn (constantly 0)})

(defn- id-of [qn] (digest/generate-entry-id qn project-id))

(def ^:private contains-query
  "The card's acceptance query: every protocol-structural :contains edge."
  '[:find ?from ?to
    :where
    [?e :kg-edge/relation :contains]
    [?e :kg-edge/source-type :protocol-structural]
    [?e :kg-edge/from ?from]
    [?e :kg-edge/to ?to]])

(deftest a-real-scan-lands-protocol-contains-edges-queryable-by-datalog
  (let [{:keys [status value error]}
        (sandbox/run!
         {:tree fixture-tree}
         (fn [{:keys [root]}]
           (let [report (scan/scan-project-full!
                         {:scope root :ports (scan-ports root)})]
             {:report report
              :rows   (set (slots/query :carto contains-query))
              :types  (set (map first (slots/query
                                       :carto
                                       '[:find ?st :where [?e :kg-edge/source-type ?st]])))})))
        {:keys [report rows types]} value]
    (is (= :ok status) (pr-str error))
    (testing "the scan itself completed against the fixture"
      (is (empty? (:errors report)) (pr-str (:errors report)))
      (is (= :ok (get-in report [:kondo-union :status])) (pr-str (:kondo-union report)))
      (is (= 2 (:files report)) "src/fx/proto.clj plus the discovered deps.edn"))

    (testing "the card's Datalog query returns exactly each protocol's own methods"
      (is (= #{[(id-of "fx.proto/Reader") (id-of "fx.proto/read-it")]
               [(id-of "fx.proto/Reader") (id-of "fx.proto/peek-it")]
               [(id-of "fx.proto/Writer") (id-of "fx.proto/write-it")]}
             rows)
          "two protocols in one file: no cross join, and helper is not contained"))
    (testing "the method set under the card's [:find ?to] form"
      (is (= #{(id-of "fx.proto/read-it") (id-of "fx.proto/peek-it")
               (id-of "fx.proto/write-it")}
             (set (map second rows)))))
    (testing "the edges were stamped with the protocol-structural tier"
      (is (contains? types :protocol-structural)))))
