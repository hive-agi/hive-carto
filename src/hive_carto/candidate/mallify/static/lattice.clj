;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.candidate.mallify.static.lattice
  "The malli adapter for `hive-contracts.lattice/ILattice`.

   Ordered by admissiveness: `:any` admits everything, two enums merge into one
   enum, anything else accumulates as `:or`. Alternatives are canonicalised by
   printed form so a join does not depend on the order its evidence arrived in
   — without that the join is neither commutative nor associative, and the
   weaker-or-equal guarantee it underwrites collapses.

   Conformance is decided by `hive-contracts.lattice/law-violations`, which knows
   nothing about malli."
  (:require [clojure.walk :as walk]
            [hive-contracts.lattice :as lat]
            [malli.core :as m]
            [malli.util :as mu]))

(def top
  "Admits everything."
  :any)

(def bottom
  "No evidence. Identity of join; never rendered into a schema."
  ::bottom)

(defn- enum?
  [s]
  (and (vector? s) (= :enum (first s))))

(defn- alternatives
  "The alternatives `s` denotes, flattening a top-level `:or`."
  [s]
  (if (and (vector? s) (= :or (first s)))
    (rest s)
    [s]))

(defn- map-schema?
  "True when `s` is a malli `:map` schema."
  [s]
  (and (vector? s) (= :map (first s))))

(declare normalize)

(defn- canonicalise
  "Put `form` in normal form: every nested `:or` re-normalised and every `:map`
   entry list ordered.

   `mu/union` merges entries correctly but leaves both orders arbitrary, so a
   merge is only lawful once this has run over its output."
  [form]
  (walk/postwalk
   (fn [x]
     (cond
       (and (vector? x) (= :or (first x)))  (normalize (rest x))
       (and (vector? x) (= :map (first x))) (into [:map] (sort-by pr-str (rest x)))
       :else                                x))
   form))

(defn- merge-maps
  "Fold map schemas into one. Entry merging and required/optional resolution
   are malli's job; the ordering it leaves behind is ours."
  [ms]
  (when (seq ms)
    (canonicalise (m/form (reduce (fn [a b] (mu/union a b)) ms)))))

(defn- normalize
  "Canonical schema for `alts`.

   Nested `:or`s are FLATTENED first — `canonicalise` calls this directly, not
   through `join`, so it cannot rely on the caller having splatted them, and a
   surviving `[:or [:or ...] ...]` breaks idempotence.

   Then every MERGEABLE KIND collapses to a single representative — enums into
   one enum, maps into one merged map — and the survivors are ordered by
   printed form. Collapsing has to happen here rather than in `join`, or a map
   that meets a non-map inside an `:or` never gets merged and associativity
   fails."
  [alts]
  (let [alts        (distinct (mapcat alternatives alts))
        enums       (filter enum? alts)
        maps        (filter map-schema? alts)
        others      (distinct (remove #(or (enum? %) (map-schema? %)) alts))
        merged-enum (when (seq enums)
                      (into [:enum] (sort-by pr-str (distinct (mapcat rest enums)))))
        merged-map  (merge-maps maps)
        all         (sort-by pr-str (cond-> (vec others)
                                      merged-enum (conj merged-enum)
                                      merged-map  (conj merged-map)))]
    (cond
      (empty? all)      bottom
      (= 1 (count all)) (first all)
      :else             (into [:or] all))))

(defn- canonicalise
  "Re-normalise every `:or` inside `form`.

   `mu/union` merges map ENTRIES correctly but builds each merged value with
   its own `[:or a b]`, which is order-dependent — so delegating to it without
   this walk reintroduces the commutativity failure one level down."
  [form]
  (walk/postwalk
   (fn [x] (if (and (vector? x) (= :or (first x))) (normalize (rest x)) x))
   form))

(defrecord MalliLattice []
  lat/ILattice
  (top [_] top)
  (bottom [_] bottom)
  (join [_ a b]
    (cond
      (= bottom a) b
      (= bottom b) a
      (= top a)    top
      (= top b)    top
      (= a b)      a
      :else        (normalize (concat (alternatives a) (alternatives b))))))

(def malli-lattice
  "The singleton adapter; it carries no state."
  (->MalliLattice))

(defn join-all
  "Join of every schema in `ss`, rendered so no evidence becomes `:any`."
  [ss]
  (lat/->value malli-lattice (lat/join-all malli-lattice ss)))

(defn admits-all?
  "True when `wide` is weaker-or-equal to `narrow`."
  [wide narrow]
  (lat/admits-all? malli-lattice wide narrow))

(m/=> join-all    [:=> [:cat [:sequential :any]] :any])
(m/=> admits-all? [:=> [:cat :any :any] :boolean])
