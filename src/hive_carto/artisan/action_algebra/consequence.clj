;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.consequence
  "What executing an action WOULD do, as a value, computed before it executes.

   An action is already data. Its consequence is not: today a caller learns
   what a plan touched by applying it and looking. This turns the second half
   into a value too, so intent and consequence are the same kind of thing and
   a caller can decide against the prediction rather than against the effect.

   Everything here is derived from what PLANNING already produced. Territory
   resolution has run by then, so callers and related memories are in hand;
   the patch names its own files; the law gate and reversibility are recorded.
   No layer re-reads the world, and none is recomputed at execution time.

   Every layer ABSTAINS rather than guessing. `nil` means the layer was not
   observed and is never a negative observation: an unresolved caller layer
   reads as nil, not as zero callers, because 'nobody calls this' and 'nobody
   looked' license completely different decisions.

   PURE apart from `compiles-fn`, which a caller injects when it wants the
   stronger claim and omits when it does not."
  (:require [hive-carto.artisan.action-algebra.contract :as contract]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [malli.core :as m]
            [hive-carto.artisan.carto.algebra.schema :as ps]))

(def Consequence
  "The predicted effect of one planned action."
  [:map {:closed false}
   [:consequence/qn [:string {:min 1}]]
   [:consequence/files [:vector :string]]
   [:consequence/reversible? [:maybe :boolean]]
   [:consequence/law-ok? [:maybe :boolean]]
   [:consequence/tier [:maybe :keyword]]
   [:consequence/callers [:maybe [:vector :string]]]
   [:consequence/stale-memories [:maybe [:vector :string]]]
   [:consequence/compiles? [:maybe :boolean]]])

(defn- as-vec
  "`x` as a vector of strings, or nil when it was never observed. An EMPTY
   observed collection stays an empty vector — observing nothing is an
   observation."
  [x]
  (when (coll? x) (into [] (map str) x)))

(defn touched-files
  "Files `patch` would write. Empty when the patch names none."
  [patch]
  (or (some-> patch patch/patch-files vec) []))

(defn consequence
  "The `Consequence` of executing one planned action.

   `planned` is a `mallify-plan` row (`:mallify/qn`, `:mallify/patch`,
   `:mallify/law-ok?`, `:mallify/reversible?`); `ctx` is the plan context that
   produced it, whose `:callers` and `:related-memories` are reused rather
   than re-resolved.

   opts:
     :compiles-fn  patch -> boolean, asked whether the result would compile.
                   Omitted, or throwing, leaves `:consequence/compiles?` nil —
                   unobserved, not 'will not compile'.
     :provenance   provenance of the contract being installed; caps the tier."
  ([planned ctx] (consequence planned ctx {}))
  ([planned ctx {:keys [compiles-fn provenance]}]
   (let [p (:mallify/patch planned)]
     {:consequence/qn             (str (:mallify/qn planned))
      :consequence/files          (touched-files p)
      :consequence/reversible?    (when (some? (:mallify/reversible? planned))
                                    (boolean (:mallify/reversible? planned)))
      :consequence/law-ok?        (when (some? (:mallify/law-ok? planned))
                                    (boolean (:mallify/law-ok? planned)))
      :consequence/tier           (when provenance
                                    (get contract/max-discharge-tier
                                         (contract/kind-of provenance)))
      :consequence/callers        (as-vec (:callers ctx))
      :consequence/stale-memories (as-vec (:related-memories ctx))
      :consequence/compiles?      (when (ifn? compiles-fn)
                                    (try (boolean (compiles-fn p))
                                         (catch Throwable _ nil)))})))

(defn blast-radius
  "How far `consequence` reaches: files touched plus callers put at risk.

   nil when the caller layer was not observed — a radius computed from files
   alone would understate it and read as a measurement."
  [c]
  (when-let [callers (:consequence/callers c)]
    (+ (count (:consequence/files c)) (count callers))))

(defn predict
  "`Consequence` for every planned row of a `mallify-plan` report.

   `ctx-fn` is the same collaborator planning used, so the prediction is made
   against the territory the plan was made against and not a later one. A row's
   own recorded provenance is used unless `opts` overrides it."
  ([report ctx-fn] (predict report ctx-fn {}))
  ([report ctx-fn opts]
   (mapv (fn [row]
           (consequence row
                        (try (ctx-fn (:mallify/qn row)) (catch Throwable _ nil))
                        (assoc opts :provenance
                               (or (:provenance opts) (:mallify/provenance row)))))
         (:mallify/planned report))))

(m/=> consequence [:function
                   [:=> [:cat [:maybe :map] [:maybe :map]] Consequence]
                   [:=> [:cat [:maybe :map] [:maybe :map] [:maybe :map]] Consequence]])
(m/=> predict [:function
               [:=> [:cat [:maybe :map] ifn?] [:vector Consequence]]
               [:=> [:cat [:maybe :map] ifn? [:maybe :map]] [:vector Consequence]]])

(m/=> blast-radius  [:=> [:cat :map] [:maybe :int]])
(m/=> touched-files [:=> [:cat [:maybe ps/Patch]] [:vector :string]])
