;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.apply.deleted-snippet-cleanup-test
  "Focused contract tests for coordinate-safe carto snippet retraction."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.apply.propagation :as propagation]
            [hive-carto.artisan.carto.apply.propagation.common :as common]))

(def ^:private project-id "deleted-snippet-test")
(def ^:private qn "sample.dupes/work")

(defn- snippet
  [id line]
  {:id   id
   :tags ["carto" (str "qn:" qn) (str "line:" line)]})

(defn- run-retraction!
  "Run the deletion branch with a tiny in-memory vector/KG bridge.
   Returns the observable state so each test asserts exactly what survived."
  [entries deleted-forms]
  (let [live-entries  (atom (into {} (map (juxt :id identity) entries)))
        deleted-ids   (atom [])
        removed-edges (atom [])
        outgoing      {"entry-line-7"
                       [{:kg-edge/id "edge-out"
                         :kg-edge/from "entry-line-7"
                         :kg-edge/to "callee"}]}
        incoming      {"entry-line-7"
                       [{:kg-edge/id "edge-in"
                         :kg-edge/from "caller"
                         :kg-edge/to "entry-line-7"}]}
        bridges       {'hive-carto.structural/outline
                       (fn [_] {:forms []})
                       'hive-mcp.knowledge-graph.edges/get-edges-from
                       #(get outgoing % [])
                       'hive-mcp.knowledge-graph.edges/get-edges-to
                       #(get incoming % [])
                       'hive-mcp.knowledge-graph.edges/remove-edge!
                       #(swap! removed-edges conj %)
                       'hive-carto.cartography.vectordb-facade/delete-entry!
                       (fn [entry-id]
                         (swap! deleted-ids conj entry-id)
                         (swap! live-entries dissoc entry-id))}]
    (with-redefs [propagation/query-carto-entries
                  (fn [tags scope & _]
                    (if (and (= project-id scope)
                             (= ["carto" (str "qn:" qn)] tags))
                      (vec (vals @live-entries))
                      []))
                  common/resolve-fn
                  #(get bridges %)]
      (propagation/supersede-snippets!
       {:file          "/tmp/deleted-snippet-test.clj"
        :project-id    project-id
        :changed-forms []
        :deleted-forms deleted-forms}))
    {:live-entries  @live-entries
     :deleted-ids   @deleted-ids
     :removed-edges @removed-edges}))

(deftest coordinate-retraction-purges-only-the-exact-snippet
  (testing "A delete at line 7 does not touch the same-qn snippet at line 3"
    (let [{:keys [live-entries deleted-ids removed-edges]}
          (run-retraction!
           [(snippet "entry-line-3" 3)
            (snippet "entry-line-7" 7)]
           [{:qn qn :deleted-lines [7 9]}])]
      (is (= ["entry-line-7"] deleted-ids)
          "only the coordinate-matching vector row is deleted")
      (is (= #{"edge-out" "edge-in"} (set removed-edges))
          "both outgoing and incoming KG edges of the deleted row are removed")
      (is (= #{"entry-line-3"} (set (keys live-entries)))
          "the same-qn sibling at line 3 remains indexed"))))

(deftest coordinate-miss-is-a-no-op
  (testing "Coordinate evidence that matches no row must not fall back to qn-wide purge"
    (let [{:keys [live-entries deleted-ids removed-edges]}
          (run-retraction!
           [(snippet "entry-line-3" 3)
            (snippet "entry-line-7" 7)]
           [{:qn qn :deleted-lines [99 101]}])]
      (is (empty? deleted-ids))
      (is (empty? removed-edges))
      (is (= #{"entry-line-3" "entry-line-7"}
             (set (keys live-entries)))))))

(deftest unambiguous-non-coordinate-retraction-still-purges
  (testing "Legacy/non-coordinate deletes remain safe when qn lookup yields one row"
    (let [{:keys [live-entries deleted-ids removed-edges]}
          (run-retraction!
           [(snippet "entry-line-7" 7)]
           [{:qn qn}])]
      (is (= ["entry-line-7"] deleted-ids))
      (is (= #{"edge-out" "edge-in"} (set removed-edges)))
      (is (empty? live-entries)))))
