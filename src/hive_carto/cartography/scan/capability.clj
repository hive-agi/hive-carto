;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.capability
  "What a scan PASS is capable of minting, as data.

   A full scan stamps its stored result with the classes the scanner had when
   it ran. The routing gate compares that stamp against `current` to decide
   whether a warm index PREDATES an edge class — a gap no delta sync can close,
   because a class-wide absence produces no changed file for the gate to see.

   PURE. No requires, so both the scan pass that writes the stamp and the
   baseline that reads it can depend on this without a load cycle."
  (:require [clojure.set :as set]))

(def families
  "Every edge family the CLOJURE scan pass mints, in the order the write phase
   runs them.

   `:dep` is the collector key `scan.loop/run-edge-write!` pulls out of its deps
   map. `:required?` marks a collector whose ABSENCE is a wiring fault rather
   than an empty family; the rest default to a []-yielding no-op.

   One entry per pass, so the classes a scan CAN mint and the classes it DOES
   write are the same list read twice.

   NOT here, and not omissions: cljel call/proto edges and :def-alias re-exports
   fold INTO the call and proto families rather than forming their own; the
   polyglot tier is a separate leg with its own staleness, which a Clojure scan
   does not run and so cannot answer for."
  [{:family :call-edges     :dep :collect-call-fn   :required? true}
   {:family :proto-edges    :dep :collect-proto-fn  :required? true}
   {:family :macroexp-edges :dep :collect-mxo-fn    :required? true}
   {:family :edn-edges      :dep :collect-edn-fn}
   {:family :schema-edges   :dep :collect-schema-fn}
   {:family :render-edges   :dep :collect-render-fn}])

(def current
  "Edge classes THIS build's scan pass mints, DERIVED from `families`.

   Gaining a class here is the act that makes every scope whose stored stamp
   predates it escalate to one full scan. That is the intended repair, and it
   is why the set is derived from the pass registry rather than restated: a
   family the write phase runs but nobody declared is the original defect,
   reproduced silently for that class."
  (into #{} (map :family) families))

(defn stamp-of
  "The edge-class stamp a stored scan `result` carries, as a set.

   `#{}` when the result is present but carries NO stamp — it was written by a
   scanner that predates stamping, which is a real observation and the common
   case on first upgrade. nil when there is no result to read, which is not an
   observation at all."
  [result]
  (when (map? result)
    (let [classes (:edge-classes result)]
      (if (coll? classes) (set classes) #{}))))

(defn missing
  "Classes `current` mints that `stamp` does not claim. `#{}` when the stamp is
   nil — an unread stamp is UNKNOWN, and unknown never justifies the expense of
   a full scan."
  [stamp]
  (if (nil? stamp)
    #{}
    (set/difference current (set stamp))))

(defn behind?
  "True when `stamp` was written by a scanner lacking a class this one mints.
   False for an unread stamp, and false once a current scan has re-stamped —
   the predicate is FALSIFIED by the scan it triggers, so it cannot loop."
  [stamp]
  (boolean (seq (missing stamp))))
