;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.locator
  "Narrow qn -> file/line location resolver (ISP).

   Extracted so that write-path consumers (insert-form, write-form,
   composites/patch-assemble) depend on `ILocator` instead of the concrete
   carto-editing interceptor or structural file-ops resolver. This is the
   anchor surface for the ROP insert-form refactor (P3).

   ── Contract ────────────────────────────────────────────────────────────
   `resolve-form-location` returns a railway Result (`hive-dsl.result`):

     ok   : {:file str :line int :col int :form-text str :entry-id str-or-nil}
     err  : :locator/bad-input   — nil/blank qn, or scope is not a string
            :locator/not-found   — qn is well-formed but no source location

   Impls MUST NOT throw across the protocol boundary. They MUST be pure
   w.r.t. (qn, scope) — same inputs produce the same Result on a given
   filesystem/KG state.

   ── Implementations ────────────────────────────────────────────────────
   - `->KGLocator`           — wraps
     `hive-carto.artisan.carto.apply.interceptors/resolve-form-location`
     (the KG-backed resolver used on the write path).
   - `->NsFallbackLocator`   — wraps
     `hive-knowledge.structural.file-ops/fallback-resolve`
     (ns->path + structural form extraction; no KG required).

   Downstream tests register a `StubLocator` against an in-memory map to
   exercise the contract impl-agnostically."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-carto.artisan.carto.apply.interceptors :as carto-interceptors]
            [hive-shape.fs.ops :as file-ops]
            [malli.core :as m]))

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol ILocator
  "Resolve a qualified-name to a file/line location. Narrow by design."
  (resolve-form-location [this qn scope]
    "Returns Result of {:file str :line int :col int :form-text str
                        :entry-id (maybe str)}
     or (r/err :locator/not-found {:qn qn :scope scope})
     or (r/err :locator/bad-input {:qn qn :scope scope})."))

;; =============================================================================
;; Input validation (shared across impls — DRY w/out breaking ISP)
;; =============================================================================

(defn- bad-input?
  "True if qn is nil/blank or not a string."
  [qn]
  (or (nil? qn)
      (not (string? qn))
      (str/blank? qn)))

(defn- normalize-loc
  "Clamp raw resolver output ({:file :line :col :form-text :entry-id})
   into the canonical ILocator ok shape. Fills missing :col with 1 and
   :entry-id with nil."
  [raw]
  {:file      (:file raw)
   :line      (:line raw)
   :col       (or (:col raw) 1)
   :form-text (:form-text raw)
   :entry-id  (:entry-id raw)})

(defn- ->ok-or-not-found
  "Wrap a raw resolver result (map or nil) in a Result.
   Nil/empty raw -> err :locator/not-found."
  [raw qn scope]
  (if (and raw (:file raw) (:line raw))
    (r/ok (normalize-loc raw))
    (r/err :locator/not-found {:qn qn :scope scope})))

;; =============================================================================
;; KG-backed impl: wraps carto-editing interceptor resolver
;; =============================================================================

(defrecord KGLocator []
  ILocator
  (resolve-form-location [_this qn scope]
    (cond
      (bad-input? qn)
      (r/err :locator/bad-input {:qn qn :scope scope})

      :else
      (let [diag (try
                   (carto-interceptors/resolve-form-location* qn scope)
                   (catch Throwable t
                     {:resolved/miss :resolved/threw
                      :resolved/data {:qn qn :scope scope
                                      :reason (.getMessage t)}}))]
        (cond
          (:resolved/loc diag)
          (->ok-or-not-found (:resolved/loc diag) qn scope)

          (:resolved/miss diag)
          (r/err :locator/not-found
                 (merge {:qn qn :scope scope
                         :reason (:resolved/miss diag)}
                        (:resolved/data diag)))

          :else
          (r/err :locator/not-found {:qn qn :scope scope}))))))

;; =============================================================================
;; NS fallback impl: wraps structural file-ops fallback-resolve
;; =============================================================================

(defrecord NsFallbackLocator []
  ILocator
  (resolve-form-location [_this qn scope]
    (cond
      (bad-input? qn)
      (r/err :locator/bad-input {:qn qn :scope scope})

      :else
      (let [raw (try
                  (file-ops/fallback-resolve qn scope)
                  (catch Throwable t
                    (r/err :locator/not-found
                           {:qn qn :scope scope
                            :reason (.getMessage t)})))]
        (if (r/err? raw)
          raw
          (->ok-or-not-found raw qn scope))))))

;; =============================================================================
;; Factory helpers (DI-friendly)
;; =============================================================================

(defn kg-locator
  "Construct a KGLocator that wraps carto-editing.interceptors/resolve-form-location."
  []
  (->KGLocator))

(defn ns-fallback-locator
  "Construct an NsFallbackLocator that wraps structural.file-ops/fallback-resolve."
  []
  (->NsFallbackLocator))

;; =============================================================================
;; Contracts (verify-ladder Rung 2)
;; =============================================================================

(def LocatorInstance
  "An ILocator implementation (opaque protocol value)."
  [:fn {:error/message "must satisfy ILocator"} #(satisfies? ILocator %)])

(m/=> kg-locator [:=> [:cat] LocatorInstance])

(m/=> ns-fallback-locator [:=> [:cat] LocatorInstance])