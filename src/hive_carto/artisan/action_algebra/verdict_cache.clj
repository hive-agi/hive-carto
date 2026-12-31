;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.verdict-cache
  "Action Algebra — ephemeral verdict store: the capability-token cache
   between `plan` and `commit`.

   `plan` produces a verdict holding a CartoPatch (a filesystem-mutating
   capability). Rather than round-trip that through the agent, the verdict is
   stored here under an opaque `verdict-id`; the agent receives only the id +
   a summary. `commit` redeems the id (verdict-handoff an earlier design decision).

   Each entry also carries the plan-time `preconditions` (touched-form
   content-hashes) so `commit` can compare-and-swap against the current
   territory and refuse a stale verdict (Map-Territory Discipline). Entries
   are single-consumption and idempotent: redeeming a consumed id returns the
   stored commit-id, never re-applies.

   Entries expire after `*ttl-ms*`. Eviction is LOUD — an expired fetch logs a
   warning and the verdict is gone, never a silent drop (mem
   `20260423213339-703fac6b`).

   Pure storage: this ns computes no patches and applies no effects beyond the
   in-memory atom + logging. Precondition hashes are computed by the caller
   (`hash-content` provided for reuse)."
  (:require [hive-spi.log.ports :as log]
            [malli.core :as m]))

(def ^:dynamic *ttl-ms*
  "Verdict lifetime. 10 min mirrors the catchup context-ref TTL."
  600000)

(defonce ^:private cache
  ;; verdict-id -> {:verdict v :preconditions {k hash} :created-at ms
  ;;                :consumed-commit-id id|nil}
  (atom {}))

(defn hash-content
  "Stable content hash for a precondition value. nil-safe (nil -> nil)."
  [s]
  (when (some? s) (hash s)))

(m/=> hash-content [:=> [:cat :any] [:maybe :int]])

(defn- expired?
  [entry now]
  (> (- now (:created-at entry)) *ttl-ms*))

(defn clear!
  "Drop every cached verdict. For tests / reset."
  []
  (reset! cache {}))

(def VerdictId
  "An opaque verdict id: a random UUID string minted by `put!`."
  :string)

(def Entry
  "A cached verdict entry. `put!` merges its `extra` map over these keys."
  [:map
   [:verdict :any]
   [:preconditions [:maybe :map]]
   [:created-at :int]
   [:consumed-commit-id :any]])

(m/=> clear! [:=> [:cat] [:map-of VerdictId Entry]])

(defn sweep-expired!
  "Evict every expired entry. Returns the count evicted; logs when non-zero."
  []
  (let [now  (System/currentTimeMillis)
        [old _] (swap-vals! cache
                            (fn [m] (into {} (remove (fn [[_ e]] (expired? e now))) m)))
        n    (- (count old) (count @cache))]
    (when (pos? n)
      (log/warn "verdict-cache: evicted" n "expired verdict(s)"))
    n))

(m/=> sweep-expired! [:=> [:cat] [:int {:min 0}]])

(defn put!
  "Store `verdict` + `preconditions` (+ optional `extra` map merged into the
   entry, e.g. {:commit-ctx ...}); return a fresh verdict-id. Sweeps expired
   entries on write."
  ([verdict preconditions] (put! verdict preconditions nil))
  ([verdict preconditions extra]
   (sweep-expired!)
   (let [id (str (java.util.UUID/randomUUID))]
     (swap! cache assoc id (merge {:verdict            verdict
                                   :preconditions      preconditions
                                   :created-at         (System/currentTimeMillis)
                                   :consumed-commit-id nil}
                                  extra))
     id)))

(m/=> put!
  [:function
   [:=> [:cat :any [:maybe :map]] VerdictId]
   [:=> [:cat :any [:maybe :map] [:maybe :map]] VerdictId]])

(defn fetch
  "Return the entry for `id`, or nil when absent or expired. An expired entry
   is evicted with a WARN — never silently dropped."
  [id]
  (when-let [entry (get @cache id)]
    (if (expired? entry (System/currentTimeMillis))
      (do (log/warn "verdict-cache: verdict" id "expired — evicting")
          (swap! cache dissoc id)
          nil)
      entry)))

(m/=> fetch [:=> [:cat [:maybe VerdictId]] [:maybe Entry]])

(defn consume!
  "Mark `id` consumed by `commit-id`. Idempotent + atomic:
     - absent/expired -> {:error :verdict-expired}
     - already consumed -> {:already-consumed <stored-commit-id>}
     - else -> {:consumed commit-id}
   Never re-applies: a second redeem of the same id returns the first commit."
  [id commit-id]
  (if (fetch id)
    (let [[old _] (swap-vals! cache
                              (fn [m]
                                (let [e (get m id)]
                                  (if (and e (not (:consumed-commit-id e)))
                                    (assoc-in m [id :consumed-commit-id] commit-id)
                                    m))))]
      (if-let [prev (get-in old [id :consumed-commit-id])]
        {:already-consumed prev}
        {:consumed commit-id}))
    {:error :verdict-expired}))

(def ConsumeResult
  "`consume!` outcome: expired, already consumed (the first commit-id), or
   freshly consumed."
  [:or
   [:map [:error [:= :verdict-expired]]]
   [:map [:already-consumed :string]]
   [:map [:consumed [:maybe :string]]]])

(m/=> consume! [:=> [:cat [:maybe VerdictId] [:maybe :string]] ConsumeResult])
