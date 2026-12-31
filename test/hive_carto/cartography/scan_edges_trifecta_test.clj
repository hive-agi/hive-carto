;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan-edges-trifecta-test
  "Trifecta tests for scan-files! edge creation (BUG: incremental scan
   skips :depends-on edge creation, making carto_cut_edges blind).

   - Unit:     scan-files! with mocked LSP data must return :edges > 0
               and actually call batch-add-kg-edges! with correct edge maps.
               Currently RED — scan-files! only creates snippets.
   - Property: for any call-graph subset, every edge whose both endpoints
               are in the name->id map is collected by collect-call-edges.
   - Golden:   pinned output shape for a 3-form incremental scan with
               2 call-graph edges and 1 protocol edge.

   All IO is mocked via injected ports. No Milvus/KG/GPU required.
   The incremental scan now injects ports instead of rebinding vars."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.golden :refer [deftest-golden]]
            [hive-carto.cartography.scan :as scan]
            [clojure.string :as str]
            [hive-carto.cartography.scan.ports :as ports]
            [hive-carto.runtime.ports :as runtime-ports]
            [hive-carto.cartography.scan.paths :as paths]
            [hive-carto.cartography.scan.collectors :as collectors]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Private fn refs (clj-kondo-clean)
;; =============================================================================

(def ^:private collect-call-edges
  (deref (resolve 'hive-carto.cartography.scan/collect-call-edges)))

;; =============================================================================
;; Mock data
;; =============================================================================

(def ^:private mock-var-defs
  "Three var-defs in shop.orders namespace, one in shop.util."
  [{:ns 'shop.orders :name 'process   :file "file:///proj/src/shop/orders.clj"}
   {:ns 'shop.orders :name 'validate  :file "file:///proj/src/shop/orders.clj"}
   {:ns 'shop.orders :name 'format-id :file "file:///proj/src/shop/orders.clj"}
   {:ns 'shop.util   :name 'log       :file "file:///proj/src/shop/util.clj"}])

(def ^:private mock-call-graph
  "Call graph: process->validate, process->log, validate->format-id."
  [{:caller-ns 'shop.orders :caller-fn 'process
    :callee-ns 'shop.orders :callee-fn 'validate
    :file "file:///proj/src/shop/orders.clj" :row 10}
   {:caller-ns 'shop.orders :caller-fn 'process
    :callee-ns 'shop.util   :callee-fn 'log
    :file "file:///proj/src/shop/orders.clj" :row 12}
   {:caller-ns 'shop.orders :caller-fn 'validate
    :callee-ns 'shop.orders :callee-fn 'format-id
    :file "file:///proj/src/shop/orders.clj" :row 20}])

(def ^:private mock-name->id
  {"shop.orders/process"   "id-process"
   "shop.orders/validate"  "id-validate"
   "shop.orders/format-id" "id-format-id"
   "shop.util/log"         "id-log"})

(def ^:private mock-outline
  {:ns-name "shop.orders"
   :forms [{:name "process"   :type :defn :private? false
            :body-str "(defn process [order] (validate order) (log :info))"
            :arities [["order"]] :docstring nil}
           {:name "validate"  :type :defn :private? false
            :body-str "(defn validate [order] (format-id (:id order)))"
            :arities [["order"]] :docstring nil}
           {:name "format-id" :type :defn- :private? true
            :body-str "(defn- format-id [id] (str \"ORD-\" id))"
            :arities [["id"]] :docstring nil}]})

;; =============================================================================
;; Named mock fns (SLAP — each mock is one named function)
;; =============================================================================

(defn- mock-lsp-data
  "Return deterministic LSP data with mock var-defs and call-graph."
  [_opts]
  {:var-defs   mock-var-defs
   :call-graph mock-call-graph})

(defn- mock-get-outline
  "Return mock outline for orders.clj, nil for everything else."
  [file-path]
  (when (str/ends-with? file-path "orders.clj")
    mock-outline))

(defn- mock-batch-add-entries
  "Simulate batch-index: map each qn to its mock ID (or generate one)."
  [entries _project-id]
  (into {} (map (fn [[qn _]] [qn (get mock-name->id qn (str "gen-" qn))])
                entries)))

(defn- mock-capture-edges
  "Create an edge-capturing mock for `stream-edges!` (the per-collector edge
   writer the scan now routes through). Captures each collector's edge-seq and
   returns the `{:committed :requested}` shape scan-files!/scan-project! expect."
  [edges-atom]
  (fn [edge-seq _scope]
    (swap! edges-atom into edge-seq)
    {:committed (count edge-seq) :requested (count edge-seq)}))

(defn- mock-resolve-existing-ids
  "Simulate resolving already-indexed snippet IDs from prior scans."
  [qn-set _project-id]
  (into {}
        (keep (fn [qn]
                (when-let [id (get mock-name->id qn)]
                  [qn id])))
        qn-set))

(defn- mock-identity-remapper [_pid _pdir _vds] identity)

(defn- mock-file-probe
  "Return an IFileProbe reporting every path as present."
  []
  (reify ports/IFileProbe
    (-exists? [_ _] true)
    (-project-has-clj-sources? [_ _] true)
    (-list-source-files [_ _ _] [])
    (-list-edn-files [_ _] [])))

;; =============================================================================
;; Mock harness
;; =============================================================================

(defn- test-ports
  "Build isolated scan-files! ports. `edges-atom` captures each collector's
   streamed edge batch; no live sidecar, store, source sync, or reconciliation."
  [edges-atom]
  {:scope-resolver-fn (fn [_] {:project-id "test-project" :project-dir "/proj"})
   :lsp-data-fn mock-lsp-data
   :remap-fn mock-identity-remapper
   :call-site-usages-fn (constantly [])
   :outline-provider (reify ports/IOutlineProvider
                       (-outline [_ file-path] (mock-get-outline file-path)))
   :embed-fn mock-batch-add-entries
   :edge-writer-fn (mock-capture-edges edges-atom)
   :snippet-resolver-fn mock-resolve-existing-ids
   :file-probe (mock-file-probe)
   :source-path-sync (reify ports/ISourcePathSync
                       (-sync-source-paths! [_ _ _] {:changed? false}))
   :sync-carto-roots-fn (fn [_] nil)
   :dependency-entries-fn (constantly {})
   :register-grammars-fn (fn [_] nil)
   :transactor-present-fn (constantly true)
   :reconcile-fn (constantly 0)
   :collectors-fn (fn [deps]
                    (assoc (collectors/build-collectors
                            (assoc deps :file-ns {}))
                           :cljel-call-graph nil))})

(defn scan-edge-summary
  "Trifecta subject: project one port-driven incremental scan to its stable
   edge shape. The input call graph comes only from the injected LSP port."
  [call-graph]
  (let [captured-edges (atom [])
        result (scan/scan-files!
                {:scope "test-project"
                 :files ["/proj/src/shop/orders.clj"]
                 :ports (assoc (test-ports captured-edges)
                               :lsp-data-fn
                               (fn [_] {:var-defs mock-var-defs
                                        :call-graph call-graph}))})]
    {:snippets      (:snippets result)
     :updated-files (:updated-files result)
     :edges         (or (:edges result) :MISSING)
     :edge-details  (->> @captured-edges
                         (mapv (fn [e] [(:from e) (:to e) (:relation e)]))
                         sort
                         vec)}))

;; =============================================================================
;; Unit tests
;; =============================================================================

(deftest scan-files!-creates-edges
  (testing "incremental scan creates :depends-on edges (not just snippets)"
    (let [captured-edges (atom [])
          result (scan/scan-files!
                  {:scope "test-project"
                   :files ["/proj/src/shop/orders.clj"]
                   :ports (test-ports captured-edges)})]
      ;; RED: scan-files! currently returns {:snippets N :updated-files N}
      ;; with NO :edges key and never calls batch-add-kg-edges!
      (is (contains? result :edges)
          "scan-files! result must include :edges count")
      (is (pos? (or (:edges result) 0))
          "scan-files! must create KG edges for call-graph data")
      (is (seq @captured-edges)
          "batch-add-kg-edges! must be called with edge data")))

  (testing "edges have correct :depends-on structure"
    (let [captured-edges (atom [])
          _ (scan/scan-files!
             {:scope "test-project"
              :files ["/proj/src/shop/orders.clj"]
              :ports (test-ports captured-edges)})
          edges @captured-edges
          edge-set (set (map (juxt :from :to) edges))]
      (is (= "/proj/src/shop/orders.clj"
             (paths/file-uri->path "file:///proj/src/shop/orders.clj"))
          "the real pure URI codec needs no redefinition")
      ;; process -> validate (both in name->id)
      (is (contains? edge-set ["id-process" "id-validate"])
          "process->validate edge must exist")
      ;; validate -> format-id (both in name->id)
      (is (contains? edge-set ["id-validate" "id-format-id"])
          "validate->format-id edge must exist")
      ;; All edges must be :depends-on
      (is (every? #(= :depends-on (:relation %)) edges)
          "all edges must be :depends-on"))))

(deftest scan-files!-edge-count-matches-call-graph
  (testing "edge count matches resolvable call-graph entries"
    (let [captured-edges (atom [])
          _result (scan/scan-files!
                   {:scope "test-project"
                    :files ["/proj/src/shop/orders.clj"]
                    :ports (test-ports captured-edges)})]
      ;; 3 call-graph entries, but process->log has callee in shop.util
      ;; which IS in name->id (id-log), so all 3 should resolve
      (is (= 3 (count @captured-edges))
          "all 3 call-graph edges should be created"))))

;; =============================================================================
;; Property: collect-call-edges completeness
;; =============================================================================

(def ^:private ns-pool ["ns.a" "ns.b" "ns.c" "ns.d"])
(def ^:private fn-pool ["foo" "bar" "baz" "qux" "helper"])

(def ^:private gen-call-edge
  (gen/let [caller-ns (gen/elements ns-pool)
            caller-fn (gen/elements fn-pool)
            callee-ns (gen/elements ns-pool)
            callee-fn (gen/elements fn-pool)]
    {:caller-ns (symbol caller-ns) :caller-fn (symbol caller-fn)
     :callee-ns (symbol callee-ns) :callee-fn (symbol callee-fn)}))

(tc/defspec collect-call-edges-covers-resolvable 50
  ;; Property: every call-graph edge whose both endpoints exist in name->id
  ;; is present in the output of collect-call-edges (no dropped edges).
  (prop/for-all
    [call-graph (gen/vector gen-call-edge 1 20)]
    (let [;; Build name->id from all qns that appear
          all-qns (into #{}
                        (mapcat (fn [e]
                                  [(str (:caller-ns e) "/" (:caller-fn e))
                                   (str (:callee-ns e) "/" (:callee-fn e))]))
                        call-graph)
          name->id (into {} (map-indexed (fn [i qn] [qn (str "id-" i)]) all-qns))
          edges    (collect-call-edges call-graph name->id)
          ;; Expected: every edge where both caller and callee resolve AND differ
          expected (set
                     (keep (fn [e]
                             (let [caller (str (:caller-ns e) "/" (:caller-fn e))
                                   callee (str (:callee-ns e) "/" (:callee-fn e))
                                   c-id   (name->id caller)
                                   e-id   (name->id callee)]
                               (when (and c-id e-id (not= c-id e-id))
                                 [c-id e-id])))
                           call-graph))
          actual   (set (map (juxt :from :to) edges))]
      ;; Every expected edge must be in actual
      (every? actual expected))))

(tc/defspec collect-call-edges-all-depends-on 50
  ;; Property: every edge produced has :relation :depends-on
  (prop/for-all
    [call-graph (gen/vector gen-call-edge 0 15)]
    (let [all-qns (into #{}
                        (mapcat (fn [e]
                                  [(str (:caller-ns e) "/" (:caller-fn e))
                                   (str (:callee-ns e) "/" (:callee-fn e))]))
                        call-graph)
          name->id (into {} (map-indexed (fn [i qn] [qn (str "id-" i)]) all-qns))
          edges    (collect-call-edges call-graph name->id)]
      (every? #(= :depends-on (:relation %)) edges))))

;; =============================================================================
;; Backpressure: batch-add-kg-edges! chunks large inputs
;;
;; Single 50K-edge transact-sync OOMs the JVM under datahike's persistent
;; sorted set (SoftReference under heap pressure cast-fails to ANode).
;; Chunking caps peak heap per write and lets the writer drain between
;; chunks. Pin the contract: N>chunk edges → multiple transact-sync calls,
;; each bounded by kg-edge-chunk-size, total committed = N.
;; =============================================================================

(def ^:private batch-add-kg-edges!
  (deref (resolve 'hive-carto.cartography.scan/batch-add-kg-edges!)))

(def ^:private kg-edge-chunk-size
  @(resolve 'hive-carto.cartography.scan.edge/kg-edge-chunk-size))

(defn- gen-edge [i]
  {:from (str "ns/from-" i)
   :to   (str "ns/to-" i)
   :relation :depends-on})

(deftest batch-add-kg-edges-chunks-large-input
  (testing "edges past chunk size split into bounded transact-sync calls"
    (let [n         (* 3 (inc kg-edge-chunk-size))  ;; force >3 chunks
          calls     (atom [])
          ;; :carto-slot transact! is 2-arg (slot, tx-data) via slots/transact!.
          mock-tx   (fn [_slot tx-data]
                      (swap! calls conj (count tx-data))
                      ;; tx-report shape: each datom appears in :tx-data
                      ;; with :added true. Mock minimal viable shape.
                      {:tx-data (mapv (fn [_] {:added true}) tx-data)})]
      ;; Installs a PORT rather than redefining a resolve seam by symbol:
      ;; the transactor is reached through `cartography.slots`, and stubbing
      ;; the old host symbol stopped intercepting once that moved.
      (runtime-ports/with-ports {:kg/slot-transact! mock-tx}
        (let [committed (batch-add-kg-edges!
                          (mapv gen-edge (range n))
                          "test-scope")]
          (is (= n committed)
              "every edge counted as committed across all chunks")
          (is (> (count @calls) 1)
              (str "expected multiple transact-sync calls, got " (count @calls)))
          (is (every? #(<= % kg-edge-chunk-size) @calls)
              (str "every chunk bounded by kg-edge-chunk-size — got "
                   (vec @calls)))
          (is (= n (apply + @calls))
              "total datoms across chunks equals input edge count"))))))

(deftest batch-add-kg-edges-partial-chunk-failure-survives
  (testing "one failing chunk does not abort the rest"
    (let [n         (* 3 kg-edge-chunk-size)
          call-idx  (atom 0)
          mock-tx   (fn [_slot tx-data]
                      (let [i (swap! call-idx inc)]
                        (if (= i 2)
                          (throw (ex-info "datahike writer dead" {}))
                          {:tx-data (mapv (fn [_] {:added true}) tx-data)})))]
      ;; Installs a PORT rather than redefining a resolve seam by symbol:
      ;; the transactor is reached through `cartography.slots`, and stubbing
      ;; the old host symbol stopped intercepting once that moved.
      (runtime-ports/with-ports {:kg/slot-transact! mock-tx}
        (let [committed (batch-add-kg-edges!
                          (mapv gen-edge (range n))
                          "test-scope")]
          (is (pos? committed)
              "surviving chunks still committed despite mid-batch failure")
          (is (< committed n)
              "failed chunk's datoms not counted"))))))

;; =============================================================================
;; Golden: 3-form incremental scan shape
;; =============================================================================

(deftest-golden scan-files-edge-shape
  "test/golden/cartography/scan-files-edge-shape.edn"
  (scan-edge-summary mock-call-graph))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta scan-files-ports-edge-contract
  hive-carto.cartography.scan-edges-trifecta-test/scan-edge-summary
  {:golden-path "test/golden/cartography/scan-files-ports-edges.edn"
   :cases {:three-calls mock-call-graph
           :no-calls []
           :one-call [(first mock-call-graph)]}
   :gen (gen/elements [mock-call-graph [(first mock-call-graph)] []])
   :pred (fn [{:keys [snippets updated-files edges edge-details]}]
           (and (= 3 snippets)
                (= 1 updated-files)
                (= edges (count edge-details))
                (every? #(= :depends-on (nth % 2)) edge-details)))
   :property-type :pred
   :num-tests 30
   :mutations [["drop-call-edges"
                (fn [_] {:snippets 3 :updated-files 1 :edges 0 :edge-details []})]
               ["wrong-edge-relation"
                (fn [calls]
                  (let [out (scan-edge-summary calls)]
                    (update out :edge-details
                            (fn [edges] (mapv #(assoc % 2 :implements) edges)))))]]})
