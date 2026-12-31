;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.tier
  "Which foreign LANGUAGE TIER, if any, owns a file.

   Carto asks an ORDERED CHAIN of `ITierSource` plugs. Two ship today: the
   registry a mounted tier addon populates, and the descriptor
   `cartography.lang.go` pulls by symbol. The registry is asked first — a host
   that mounted or replaced a tier is the authority over a descriptor pulled
   by name. A third source is a third record in the chain and no edit here.

   A path the Clojure tier owns answers nil, and nil is the whole
   compatibility story: every Clojure caller falls through this namespace
   untouched.

   Rationale: an earlier design decision, 20260901162419-4b72a136."
  (:require [clojure.string :as str]
            [hive-carto.cartography.lang.descriptor-tier :as dt]
            [hive-carto.cartography.lang.go :as go]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.resolve :as hcr]
            [malli.core :as m]))

(defn extension
  "The extension of `path`'s BASENAME, lowercased, without the dot; nil when
   there is none.

   Taken from the basename because a dotted DIRECTORY (`/a.b/Makefile`) would
   otherwise yield a bogus extension and read as foreign."
  [path]
  (when (string? path)
    (let [base (subs path (inc (or (str/last-index-of path "/") -1)))
          dot  (str/last-index-of base ".")]
      (when (and dot (< (inc dot) (count base)))
        (str/lower-case (subs base (inc dot)))))))

(m/=> extension [:=> [:cat :any] [:maybe :string]])

;; =============================================================================
;; The plugs
;; =============================================================================

(defrecord RegistryTierSource [lookup-sym]
  ports/ITierSource
  (tier-for [_ path]
    (when-let [lookup (hcr/try-resolve lookup-sym)]
      (dt/->tier (try (lookup path) (catch Throwable _ nil))))))

(defrecord DescriptorPullSource [descriptor-fn]
  ports/ITierSource
  (tier-for [_ path]
    (when-let [ext (extension path)]
      (when-let [t (dt/->tier (try (descriptor-fn) (catch Throwable _ nil)))]
        (when (ports/claims-extension? t ext) t)))))

(def registry-lookup-sym
  "hive-shape's registry lookup, spelled once.

   A second spelling is how `verify.rungs` and `verify.typed` disagreed for as
   long as a dot was missing from one of them."
  'hive-shape.lang.registry/tier-for-path)

(def registry-tiers-sym
  "hive-shape's registry enumeration, spelled once."
  'hive-shape.lang.registry/tiers)

(def default-sources
  "The chain, in precedence order."
  [(->RegistryTierSource registry-lookup-sym)
   (->DescriptorPullSource #'go/descriptor)])

;; =============================================================================
;; The facade
;; =============================================================================

(defn tier-for-path
  "The tier claiming `path`, or nil. First plug in the chain to answer wins."
  ([path] (tier-for-path path default-sources))
  ([path sources] (some #(ports/tier-for % path) sources)))

(defn foreign?
  "True when some foreign tier claims `path`."
  ([path] (some? (tier-for-path path)))
  ([path sources] (some? (tier-for-path path sources))))

(defn any-tier?
  "True when at least one foreign tier is reachable at all.

   The cheap gate a caller runs BEFORE paying for a qn resolution whose answer
   it would discard: on a classpath with no tier library every foreign route
   costs a failed var lookup and nothing else."
  []
  (boolean
   (or (when-let [tiers (hcr/try-resolve registry-tiers-sym)]
         (try (seq (tiers)) (catch Throwable _ nil)))
       (go/descriptor))))

(defn all-tiers
  "Every foreign tier reachable through the chain, as promoted values,
   distinct by language.

   The registry first, since a host that mounted or replaced a tier is the
   authority; then the pulled descriptor, for a language the registry does
   not already hold. Never throws: an absent library contributes nothing."
  []
  (let [registered (when-let [tiers (hcr/try-resolve registry-tiers-sym)]
                     (try (vals (tiers)) (catch Throwable _ nil)))
        pulled     (try (go/descriptor) (catch Throwable _ nil))]
    (reduce (fn [acc t]
              (if (some #(= (ports/language %) (ports/language t)) acc)
                acc
                (conj acc t)))
            []
            (keep dt/->tier (concat registered (when pulled [pulled]))))))
