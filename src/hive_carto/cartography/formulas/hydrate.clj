;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.hydrate
  "Smell hydration: attach the target form's SOURCE facts (:file :source :args
   :requires) that a rewrite-shaped formula needs but a coordinate-only
   detector row does not carry.

   The fetcher is a PORT — `(fn [qn] -> {:file :source :args :requires} | nil)`
   — registered by the boundary that owns carto IO. With no fetcher registered
   `hydrate` is identity, so the rule-chain stays pure and testable, and a
   detector that already carries source (case-ladder) is never re-read.

   Contract: hydration is ADDITIVE ONLY. A key the detector supplied always
   wins; a fetcher that returns nil, returns junk, or throws leaves the smell
   untouched. Hydration never fails a selection — an unhydratable smell simply
   reaches its bind-fn as-is and is refused there as `:formula/insufficient-smell`."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-carto.runtime.ports :as ports]
            [malli.core :as m]))

;; =============================================================================
;; The port
;; =============================================================================

(defonce source-fetcher
  (atom nil))

(defn register-fetcher!
  "Install `f` as the source fetcher. Returns `f`."
  [f]
  (reset! source-fetcher f)
  f)

(defn unregister-fetcher!
  "Drop the installed fetcher. The symmetric half of `register-fetcher!` — a
   test that injects one removes it rather than leaving the port mutated."
  []
  (reset! source-fetcher nil))

(defn fetcher
  "The installed fetcher | nil."
  []
  @source-fetcher)

;; =============================================================================
;; Hydration (pure given a fetcher)
;; =============================================================================

(def hydratable-keys
  "Facts a fetcher may contribute. Order-stable for reporting."
  [:file :source :args :requires])

(defn- fetch-into
  "Fill the MISSING `hydratable-keys` of `m` from `fetched`. A key the
   detector supplied always wins."
  [m fetched]
  (reduce (fn [acc k]
            (let [v (get fetched k)]
              (if (and (some? v) (nil? (get acc k)))
                (assoc acc k v)
                acc)))
          m
          hydratable-keys))

(defn related-hydrated?
  "True when every qn the smell declares under `:related-qns` already has its
   facts under `:related`. Vacuously true for a smell that declares none."
  [smell]
  (every? #(map? (get-in smell [:related %])) (:related-qns smell)))

(defn hydrated?
  "True when `smell` already carries the source facts a rewrite formula needs:
   a non-blank :source, a non-empty :args, and the facts of every qn it
   declares under `:related-qns`."
  [smell]
  (and (not (str/blank? (str (:source smell))))
       (seq (:args smell))
       (related-hydrated? smell)
       true))

(m/=> hydrated? [:=> [:cat :map] :boolean])

(defn hydrate
  "Smell -> smell, with any MISSING `hydratable-keys` filled from `f`'s answer
   for its :qn, and the facts of every qn it declares under `:related-qns`
   filled under `:related` (qn -> hydratable-keys map).

   A projection that edits a SECOND form — inlining a callee into its caller,
   relocating a form its callers reference — needs that form's source too, and
   `:qn` names only the first. `:related-qns` is how a smell asks for the rest;
   the fetcher stays the single IO seam.

   Identity when the smell is already hydrated, when `f` is nil, or when `f`
   yields no usable map. A smell with no :qn still resolves its related qns.
   Never throws."
  ([smell] (hydrate smell (fetcher)))
  ([smell f]
   (if (or (nil? f) (hydrated? smell))
     smell
     (let [qn   (:qn smell)
           self (if (str/blank? (str qn))
                  smell
                  (let [fetched (rescue nil (f qn))]
                    (if (map? fetched) (fetch-into smell fetched) smell)))]
       (reduce (fn [acc rq]
                 (if (or (str/blank? (str rq))
                         (map? (get-in acc [:related rq])))
                   acc
                   (let [fetched (rescue nil (f rq))]
                     (if (map? fetched)
                       (assoc-in acc [:related rq]
                                 (select-keys fetched hydratable-keys))
                       acc))))
               self
               (:related-qns self))))))

(m/=> hydrate
  [:function
   [:=> [:cat :map] :map]
   [:=> [:cat :map [:maybe [:fn ports/invokable?]]] :map]])
