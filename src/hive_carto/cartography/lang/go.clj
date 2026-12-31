;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.lang.go
  "The Go tier, pulled from hive-shape-go.

   hive-shape-go publishes `descriptor`, an inert map naming its render, edit,
   extent, verify and validate entry points as symbols. This is the only place
   carto spells that library's name, and everything resolves at CALL time
   through `hive-carto.resolve/try-resolve`. No atom, no registration.

   The enumeration of entry points comes from the descriptor's own
   `entry-symbols`, never from a list held here.

   Rationale: an earlier design decision."
  (:require [hive-carto.resolve :as hcr]))

(def descriptor-sym
  "The one symbol carto spells to reach the Go tier."
  'hive-shape-go.descriptor/descriptor)

(def entry-symbols-sym
  "The descriptor's own enumeration of what it names. Read, never
   reimplemented on this side."
  'hive-shape-go.descriptor/entry-symbols)

(defn report
  "Probe the Go tier. Never throws.

   {:key :go-tier :status :ok   :details {:language :extensions
                                          :entry-points n :limits [kw...]}}
   {:key :go-tier :status :skip :details {:reason :dependency-missing
                                          :missing [sym...] :hint str}}
   {:key :go-tier :status :fail :details {:reason :entry-point-missing
                                          :missing [sym...]}}

   `:limits` names what the tier cannot do rather than leaving a caller to
   discover it: a nil `:parse` means read-form cannot round-trip Go through
   form-data, only address it."
  []
  (let [d-var (hcr/try-resolve descriptor-sym)
        e-var (hcr/try-resolve entry-symbols-sym)
        absent (cond-> []
                 (nil? d-var) (conj descriptor-sym)
                 (nil? e-var) (conj entry-symbols-sym))]
    (if (seq absent)
      {:key :go-tier :status :skip
       :details {:reason :dependency-missing
                 :missing absent
                 :hint "hive-shape-go is not on the classpath"}}
      (let [d       @d-var
            syms    (vec (e-var d))
            missing (vec (remove hcr/try-resolve syms))]
        (if (seq missing)
          {:key :go-tier :status :fail
           :details {:reason :entry-point-missing
                     :missing missing
                     :hint "the descriptor names a var that does not resolve"}}
          {:key :go-tier :status :ok
           :details {:language     (:language d)
                     :extensions   (:extensions d)
                     :entry-points (count syms)
                     :limits       (cond-> []
                                     (nil? (:parse d)) (conj :no-parser))}})))))

(defn available?
  "True iff the Go tier is present AND every entry point it names resolves.

   Not memoized: the answer is a property of the current classpath."
  []
  (= :ok (:status (report))))

(defn descriptor
  "The Go tier's descriptor map, or nil when the library is absent."
  []
  (some-> (hcr/try-resolve descriptor-sym) deref))

(defn entry
  "Resolve one entry point by its path in the descriptor, e.g. [:render :file]
   or [:verify]. The Var, or nil when the tier or that entry is absent."
  [path]
  (some-> (descriptor) (get-in path) hcr/try-resolve))
