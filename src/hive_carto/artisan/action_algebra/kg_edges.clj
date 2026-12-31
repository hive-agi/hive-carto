;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.kg-edges
  "Action Algebra — Undo-history v2 Phase 3: project the commit DAG into the
   KG as advisory edges.

   The action-log (store.clj) already records the commit DAG via :commit/parent-id.
   Phase 3 mirrors that lineage — plus the commit↔qn touch relation built on the
   `commit/touched-qns` groundwork — into the queryable KG as :kg-edge rows, so a
   caller can ask the graph 'which commits touched qn X' or 'what is this commit's
   lineage' alongside the code graph.

   `commit-edges` is PURE (a literal commit map exercises it). The write
   (`project-commit-edges!`) is an ADVISORY, OPT-IN effect: it never blocks
   `commit!`, is rescued, and writes to a caller-chosen slot (default :default)
   only when explicitly enabled — so the AA tests and the hot commit path never
   contend on the live KG unless asked."
  (:require [hive-dsl.result :as r]
            [hive-carto.cartography.slots :as slots]
            [malli.core :as m]))

(def relations
  "The two advisory relations Phase 3 projects."
  {:follows    :commit/follows       ; commit -> its parent commit
   :touches-qn :commit/touches-qn})  ; commit -> a qn it read/wrote

(defn- edge
  "One :kg-edge row with a DETERMINISTIC id derived from (from,relation,to), so
   re-projecting the same commit is an idempotent upsert, not a duplicate."
  [from rel to scope]
  {:kg-edge/id       (str "commit-edge:" (name rel) ":" from "->" to)
   :kg-edge/from     from
   :kg-edge/to       to
   :kg-edge/relation rel
   :kg-edge/scope    scope})

(defn commit-edges
  "Pure: project a commit into advisory KG edge rows.

     commit --:commit/follows--> parent-id        (only when a parent exists)
     commit --:commit/touches-qn--> qn            (one per touched qn)

   `m` keys: :id (required), :parent-id (nil/'' = root), :qns (touched qns).
   `scope` tags every edge. Returns a distinct vec of edge maps (empty when the
   commit is a root with no touched qns)."
  [{:keys [id parent-id qns]} scope]
  (when (and (string? id) (seq id))
    (let [follows  (when (and (string? parent-id) (seq parent-id))
                     [(edge id (:follows relations) parent-id scope)])
          touches  (->> (distinct (filter (every-pred string? seq) (or qns [])))
                        (mapv #(edge id (:touches-qn relations) % scope)))]
      (vec (concat follows touches)))))

(defn project-commit-edges!
  "Advisory effect: write `commit`'s Phase-3 edges into `slot` via the KG slots
   transactor. Best-effort + rescued — NEVER blocks commit! and degrades to nil
   on any backend miss. `qns` are the patch's touched qns (commit/touched-qns).
   No-op without a scope, a slot, or any edges. Returns the tx-report or nil."
  [commit qns scope slot]
  (when (and scope slot)
    (r/rescue nil
      (let [rows (commit-edges {:id        (:commit/id commit)
                                :parent-id (:commit/parent-id commit)
                                :qns       qns}
                               scope)]
        (when (seq rows)
          (slots/transact! slot (vec rows)))))))

(def EdgeRow
  "One advisory :kg-edge row."
  [:map
   [:kg-edge/id :string]
   [:kg-edge/from :string]
   [:kg-edge/to :string]
   [:kg-edge/relation [:enum :commit/follows :commit/touches-qn]]
   [:kg-edge/scope :any]])

(def ^:private CommitRef
  "The commit fields `commit-edges` reads. Ids generate from a small pool so
   parents, roots and repeated qns all occur."
  [:map
   [:id [:maybe [:string {:gen/elements ["c1" "c2" ""]}]]]
   [:parent-id {:optional true} [:maybe [:string {:gen/elements ["c0" ""]}]]]
   [:qns {:optional true} [:maybe [:sequential [:maybe [:string {:gen/elements ["a/x" "a/y" ""]}]]]]]])

(m/=> commit-edges [:=> [:cat CommitRef :any] [:maybe [:vector EdgeRow]]])
(m/=> project-commit-edges! [:=> [:cat [:maybe :map] [:maybe [:sequential :string]]
                                  [:maybe :string] [:maybe [:enum :none]]]
                             :any])
