;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.delta
  "Pure pre-scan admission gate for `carto scan`.

   `baseline/classify` already decides :cold | :warm-stale | :warm-fresh from a
   query-stale snapshot; this ns does NOT restate that. It adds the two axes a
   plain baseline lookup cannot see — an explicit caller override and a
   source-coverage change that widens the file set beyond what the stored
   hashes ever tracked — and folds all three into one skip/scan verdict.

   No IO, no state: the probe is computed by the caller and handed in.

   Fail-safe contract: every uncertain input answers `:skip? false`. A wrong
   `false` costs a full scan (the pre-gate behaviour); a wrong `true` leaves a
   silently stale index."
  (:require [malli.core :as m]))

(defn decide
  "Decide whether the full scan pipeline can be skipped for one scope.

   probe:
     :force?            — caller demanded a rebuild regardless of delta
     :coverage-changed? — source-path sync forced a fresh dump, so files
                          outside the previous coverage are untracked and the
                          baseline cannot see them
     :strategy          — `baseline/classify` verdict, or nil when the
                          query-stale collect itself failed
     :stored-count      — tracked file hashes, carried for the skip message

   Returns {:skip? bool :reason kw}."
  [{:keys [force? coverage-changed? strategy]}]
  (cond
    force?                   {:skip? false :reason :forced}
    coverage-changed?        {:skip? false :reason :coverage-changed}
    (nil? strategy)          {:skip? false :reason :detection-failed}
    (= :warm-fresh strategy) {:skip? true  :reason :up-to-date}
    :else                    {:skip? false :reason strategy}))

(defn skipped-result
  "Synthetic `scan-project!` result for a skipped scope. Shaped like a real
   result so `status`, `finalize-scope!` and the catchup readiness probe keep
   working, with the counters explicitly zeroed and `:skipped` set."
  [project-id stored-count]
  {:skipped  true
   :reason   :up-to-date
   :scope    project-id
   :files    0
   :snippets 0
   :edges    0
   :hashes   (or stored-count 0)
   :errors   []
   :warnings []
   :message  (str "No file changes since the last scan (" (or stored-count 0)
                  " files tracked) — skipped. Pass force=true to rebuild.")})

;; ── Schemas ──────────────────────────────────────────────────────────────

(def Strategy
  "Routing verdict from `baseline/classify`."
  [:enum :cold :warm :warm-stale :warm-fresh])

(def Probe
  "Pre-scan probe for one scope."
  [:map
   [:force? {:optional true} [:maybe :boolean]]
   [:coverage-changed? {:optional true} [:maybe :boolean]]
   [:strategy {:optional true} [:maybe Strategy]]
   [:stored-count {:optional true} [:maybe :int]]])

(def Decision
  "Gate verdict. `:skip? true` only ever pairs with `:up-to-date`."
  [:map {:closed true}
   [:skip? :boolean]
   [:reason [:enum :forced :coverage-changed :detection-failed :up-to-date
             :cold :warm :warm-stale]]])

(m/=> decide [:=> [:cat Probe] Decision])
(m/=> skipped-result [:=> [:cat :string [:maybe :int]] [:map [:skipped :boolean]]])
