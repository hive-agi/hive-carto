;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.heal-scope
  "Guarded write-side migration: normalize heterogeneous :kg-edge/scope values
   in a carto edge slot to their canonical project-id
.

   The READ side already tolerates heterogeneous scopes — `scope/resolve-scope`
   buckets a path-form scope with its project-id form at query time. This OPTIONAL heal rewrites the STORED values so
   reads no longer pay the alias-set fan-out: every edge whose scope resolves to
   project P is re-tagged :kg-edge/scope = P.

   Safety: Dry-run is the DEFAULT — `heal-scope!`
   writes NOTHING unless `:i-mean-it true`. Per-slot, so blast radius is bounded;
   a planning pass names every rewrite before any write; idempotent (re-running
   on an already-canonical slot is a no-op)."
  (:require [hive-dsl.result :as r]
            [hive-carto.cartography.scope :as scope]
            [hive-spi.log.ports :as log]
            [hive-carto.cartography.slots :as slots]))

(defn- assert-i-mean-it!
  "Throw unless `i-mean-it?` is the explicit boolean `true`. Per an earlier design decision — a KG-mutating op needs explicit, loud consent."
  [i-mean-it?]
  (when-not (true? i-mean-it?)
    (throw (ex-info
            "Refusing to heal carto scope without :i-mean-it true.
             Pass :i-mean-it true to proceed; default is dry-run."
            {:guard :i-mean-it}))))

(defn- slots-query     [] (slots/slot-fn :query))
(defn- slots-transact! [] (slots/slot-fn :transact!))

;; =============================================================================
;; Pure planning core
;; =============================================================================

(defn plan-rewrites
  "PURE: given `[[edge-id stored-scope] ...]` rows and a `canon-fn`
   (scope -> canonical pid), the rewrites needed — one per row whose canonical
   pid is a non-blank string DIFFERENT from its stored scope. A canon-fn that
   returns nil/blank or the same scope contributes no rewrite (already canonical
   or unresolvable → left untouched, never fabricated)."
  [rows canon-fn]
  (->> (or rows [])
       (keep (fn [[id s]]
               (let [pid (canon-fn s)]
                 (when (and (string? pid) (seq pid) (not= pid s))
                   {:edge-id id :from-scope s :to-pid pid}))))
       vec))

(defn summarize
  "Pure: group rewrites into a per-(from->to) summary vec."
  [rewrites]
  (->> rewrites
       (group-by (juxt :from-scope :to-pid))
       (mapv (fn [[[from to] es]] {:from-scope from :to-pid to :edge-count (count es)}))))

;; =============================================================================
;; Read-only planning (effect = the slot query only)
;; =============================================================================

(defn scope-rewrites
  "Read-only: the non-canonical :kg-edge/scope rewrites for `slot`. Empty when
   the slot query fn is unavailable (degrades, never throws)."
  [slot]
  (if-let [q (slots-query)]
    (plan-rewrites (r/rescue [] (q slot '[:find ?id ?s
                                          :where [?e :kg-edge/id ?id] [?e :kg-edge/scope ?s]]))
                   scope/canonical-pid)
    []))

(defn plan-heal
  "Dry-run plan for `slot`: total + per-(from->to) summary + the rewrite list.
   No writes."
  [slot]
  (let [rw (scope-rewrites slot)]
    {:slot slot :total (count rw) :by-scope (summarize rw) :rewrites rw}))

;; =============================================================================
;; Guarded apply
;; =============================================================================

(defn heal-scope!
  "Normalize non-canonical :kg-edge/scope values in `slot` to their project-id.

   Dry-run by DEFAULT — returns the plan and writes NOTHING. To apply, pass
   `:i-mean-it true`: each non-canonical edge is
   upserted with :kg-edge/scope = canonical pid (idempotent on the unique
   :kg-edge/id). A truthy-but-not-`true` `:i-mean-it` throws (loud) rather than
   silently applying.

   Returns (r/ok {:dry-run? :slot :total/:planned :applied :by-scope})."
  [slot & {:keys [i-mean-it]}]
  (when i-mean-it (assert-i-mean-it! i-mean-it))
  (r/rescue (r/err :carto/heal-scope-failed {:slot slot})
    (let [{:keys [total by-scope rewrites]} (plan-heal slot)]
      (if-not i-mean-it
        (r/ok {:dry-run? true :slot slot :total total :by-scope by-scope :applied 0})
        (let [tx! (slots-transact!)]
          (log/warn "[carto/heal-scope] applying scope normalization"
                    {:slot slot :total total})
          (when (and tx! (seq rewrites))
            (tx! slot (mapv (fn [{:keys [edge-id to-pid]}]
                              {:kg-edge/id edge-id :kg-edge/scope to-pid})
                            rewrites)))
          (r/ok {:dry-run? false :slot slot :planned total :applied total
                 :by-scope by-scope}))))))
