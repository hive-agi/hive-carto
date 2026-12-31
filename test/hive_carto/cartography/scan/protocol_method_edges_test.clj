;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.protocol-method-edges-test
  "[CARTO-HCR] an earlier bug report. A defprotocol header owns its
   methods, but the graph held only :implements and call edges, so a Datalog
   query could not ask \"which methods does this protocol declare\".
   `collect/collect-protocol-method-edges` projects that containment as
   :contains edges (:source-type :protocol-structural) from the semantic var
   definitions; `build-collectors` folds them into the protocol family."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.scan.collect :as collect]
            [hive-carto.cartography.scan.collectors :as collectors]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.scan.edge :as edge]
            [malli.core :as m]))

(def ^:private header
  {:ns 'a.proto :name 'P :defined-by 'clojure.core/defprotocol
   :arglists [] :file "file:///a/proto.clj"})

(defn- method-row
  [nm]
  {:ns 'a.proto :name nm :defined-by 'clojure.core/defprotocol
   :arglists ["[this]"] :file "file:///a/proto.clj"})

(def ^:private ids
  {"a.proto/P" "id-P" "a.proto/m" "id-m" "a.proto/n" "id-n"})

(defn- contains-edge
  [from to]
  {:from from :to to :relation :contains
   :source-type :protocol-structural :confidence 1.0})

(def ^:private edges-args-gen
  "[var-defs name->id]: a header plus 0..4 methods, each indexed or not."
  (gen/fmap
   (fn [flags]
     (let [names (map-indexed (fn [i _] (symbol (str "m" i))) flags)
           rows  (into [header] (map method-row) names)
           ids   (into {"a.proto/P" "id-P"}
                       (keep-indexed (fn [i indexed?]
                                       (when indexed?
                                         [(str "a.proto/m" i) (str "id-m" i)])))
                       flags)]
       [rows ids]))
   (gen/vector gen/boolean 0 4)))

(defn- edges-hold?
  "Oracle: only header-to-method :contains edges, one per target."
  [out]
  (boolean
   (and (vector? out)
        (every? #(and (= :contains (:relation %))
                      (= "id-P" (:from %))
                      (= :protocol-structural (:source-type %))
                      (= 1.0 (:confidence %)))
                out)
        (= (count out) (count (distinct (map :to out)))))))

(deftrifecta protocol-method-containment-edges
  hive-carto.cartography.scan.collect/collect-protocol-method-edges
  {:golden-path "test/golden/cartography/scan/protocol-method-edges.edn"
   :cases {:header-owns-methods [[header (method-row 'm) (method-row 'n)] ids]
           :unindexed-method    [[header (method-row 'm) (method-row 'n)]
                                 {"a.proto/P" "id-P" "a.proto/m" "id-m"}]
           :unindexed-header    [[header (method-row 'm)] {"a.proto/m" "id-m"}]
           :no-header           [[(method-row 'm)] ids]
           :other-file-header   [[(assoc header :file "file:///b/other.clj") (method-row 'm)] ids]
           :header-only         [[header] ids]
           :cljs-protocol       [[(assoc header :defined-by 'cljs.core/defprotocol)
                                  (assoc (method-row 'm) :defined-by 'cljs.core/defprotocol)]
                                 ids]
           :plain-defn          [[header (assoc (method-row 'm) :defined-by 'clojure.core/defn)] ids]}
   :apply? true
   :gen edges-args-gen
   :pred edges-hold?
   :property-type :pred-fn
   :num-tests 100
   :mutations [["emit nothing" (fn [_ _] [])]
               ["emit the wrong relation"
                (fn [var-defs name->id]
                  (mapv #(assoc % :relation :implements)
                        (collect/collect-protocol-method-edges var-defs name->id)))]
               ["emit a self-loop from the header"
                (fn [var-defs name->id]
                  (conj (collect/collect-protocol-method-edges var-defs name->id)
                        (contains-edge "id-P" "id-P")))]]})

(deftest two-protocols-in-one-file-do-not-cross-join
  (let [p      (assoc header :row 1 :end-row 4)
        q      (assoc header :name 'Q :row 6 :end-row 9)
        m      (assoc (method-row 'm) :row 2)
        n      (assoc (method-row 'n) :row 7)
        ids2   (assoc ids "a.proto/Q" "id-Q")]
    (testing "each method is contained only by the protocol whose form encloses it"
      (is (= #{(contains-edge "id-P" "id-m") (contains-edge "id-Q" "id-n")}
             (set (collect/collect-protocol-method-edges [p q m n] ids2)))))
    (testing "without positions, several headers in one file own nothing"
      (is (= []
             (collect/collect-protocol-method-edges
              [header (assoc header :name 'Q) (method-row 'm)] ids2))))))

(defn- proto-family
  "The :collect-proto-fn of build-collectors over stub base collectors."
  [deps]
  (:collect-proto-fn
   (collectors/build-collectors
    (merge {:call-graph [] :file-ns {}
            :collect-call (fn [_ _] [])
            :collect-proto (fn [_ _] [])
            :collect-edn (fn [_ _] [])}
           deps))))

(deftest build-collectors-folds-containment-into-the-protocol-family
  (testing "the protocol collector returns the header-to-method :contains edge"
    (is (= [(contains-edge "id-P" "id-m")]
           ((proto-family {:var-defs [header (method-row 'm)]}) ids)))))

(deftest build-collectors-prefers-the-kondo-rows-for-containment
  (testing "LSP rows carry no :defined-by, so the explicit kondo rows decide"
    (let [lsp [(dissoc header :defined-by) (dissoc (method-row 'm) :defined-by)]]
      (is (= [] ((proto-family {:var-defs lsp}) ids)))
      (is (= [(contains-edge "id-P" "id-m")]
             ((proto-family {:var-defs lsp
                             :protocol-method-defs [header (method-row 'm)]})
              ids))))))

(deftest a-protocol-contains-edge-validates-and-projects
  (let [collected (collect/collect-protocol-method-edges [header (method-row 'm)] ids)
        e         (first collected)
        now       (java.util.Date.)]
    (testing "the collector's output satisfies the CollectedEdge contract"
      (is (= 1 (count collected)))
      (is (m/validate [:vector edge/CollectedEdge] collected)
          (pr-str (m/explain [:vector edge/CollectedEdge] collected))))
    (testing "->kg-edge-tx accepts it and the entity satisfies KgEdgeTx"
      (let [tx (edge/->kg-edge-tx now "scope" e)]
        (is (= :protocol-structural (:kg-edge/source-type tx)))
        (is (= :contains (:kg-edge/relation tx)))
        (is (= "id-P" (:kg-edge/from tx)))
        (is (= "id-m" (:kg-edge/to tx)))
        (is (m/validate edge/KgEdgeTx tx)
            (pr-str (m/explain edge/KgEdgeTx tx)))))
    (testing "an unknown source-type is still rejected by CollectedEdge"
      (is (not (m/validate edge/CollectedEdge (assoc e :source-type :made-up)))))))
