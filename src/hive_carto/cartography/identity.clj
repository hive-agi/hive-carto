;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.identity
  "Stable per-(qn, scope) identity for carto snippets.

   Carto snippets must have byte-identical UUIDs across re-scans, processes,
   and machines. KG edges (`:kg-edge/from`, `:kg-edge/to`) reference snippet
   UUIDs, so a fresh UUID per re-scan orphans every edge that pointed at the
   prior id. Identity is `(qn, scope)`; content is volatile metadata.

   Implementation: UUID v5 (RFC 4122 §4.3 — SHA-1 namespaced). Same `name`
   under same `namespace` always produces the same UUID. Java's stdlib only
   ships UUID v3 (`UUID/nameUUIDFromBytes`, MD5); v5 is computed here directly.

   v5 over v3 because: SHA-1 is the modern recommended default. MD5 is
   permitted by RFC 4122 but discouraged for new systems. The collision
   surface of v5 is wider and the algorithm is what most language stdlibs
   ship as `uuid5`. Migration cost is zero — both are deterministic; we
   just commit to v5 once and keep it forever.

   The carto namespace UUID below MUST NOT change. Every `:kg-edge/from` and
   `:kg-edge/to` in the KG was minted under it; rotating the namespace would
   invalidate every edge.

   NOT opted into CARTO-VERIFY rung 3: this ns is Java-interop heavy
   (MessageDigest, byte[], unchecked-byte) and Typed Clojure 1.4 reports 57
   FALSE type errors on it — interop nullability plus unannotated core vars.
   Rung 3 would refute correct code. Opt in pure namespaces only."
  (:import [java.security MessageDigest]
           [java.util UUID])
  (:require [malli.core :as m]
            [clojure.string :as str]))

;; =============================================================================
;; Carto namespace UUID
;;
;; Generated once via UUID v4 and frozen here as the namespace under which all
;; carto snippet identity UUIDs are computed. NEVER CHANGE — KG edges minted
;; under this namespace would all become orphans on rotation.
;; =============================================================================

(def ^:const carto-namespace-uuid
  "Stable RFC 4122 namespace UUID for carto snippet identity."
  "5b6f3e4a-9c7d-4e8f-a1b2-c3d4e5f6a7b8")

;; =============================================================================
;; UUID v5 (SHA-1 namespaced) — RFC 4122 §4.3
;;
;; Stdlib has v3 only (`UUID/nameUUIDFromBytes`, MD5). v5 is the modern
;; equivalent over SHA-1. We compute the digest over (namespace-bytes ++
;; name-bytes), trim to 16 bytes, then set version + variant bits per spec.
;; =============================================================================

(defn- uuid->bytes
  "Serialise a UUID into its 16-byte big-endian network form."
  ^bytes [^UUID u]
  (let [hi (.getMostSignificantBits u)
        lo (.getLeastSignificantBits u)
        b  (byte-array 16)]
    (dotimes [i 8]
      (aset-byte b i
                 (unchecked-byte (bit-and (bit-shift-right hi (* 8 (- 7 i))) 0xff)))
      (aset-byte b (+ i 8)
                 (unchecked-byte (bit-and (bit-shift-right lo (* 8 (- 7 i))) 0xff))))
    b))

(defn- bytes->long
  "Read 8 bytes from `b` starting at `offset` as a big-endian signed long."
  ^long [^bytes b ^long offset]
  (loop [i 0 acc 0]
    (if (= i 8)
      acc
      (recur (inc i)
             (bit-or (bit-shift-left acc 8)
                     (bit-and (long (aget b (+ offset i))) 0xff))))))

(defn uuid-v5
  "Compute UUID v5 (SHA-1 namespaced) for `name` under `namespace-uuid`.
   Deterministic — identical inputs always produce identical UUIDs."
  ^UUID [^UUID namespace-uuid ^String name]
  (let [md   (MessageDigest/getInstance "SHA-1")
        _    (.update md (uuid->bytes namespace-uuid))
        _    (.update md (.getBytes name "UTF-8"))
        full (.digest md)
        b    (java.util.Arrays/copyOf full 16)]
    ;; Version 5: high nibble of byte 6 = 0x5
    (aset-byte b 6
               (unchecked-byte (bit-or (bit-and (aget b 6) 0x0f) 0x50)))
    ;; RFC 4122 variant: high two bits of byte 8 = 10
    (aset-byte b 8
               (unchecked-byte (bit-or (bit-and (aget b 8) 0x3f) 0x80)))
    (UUID. (bytes->long b 0) (bytes->long b 8))))

;; =============================================================================
;; Canonical carto id
;; =============================================================================

(defn- normalise-scope
  "Coerce a scope value to a stable string. Accepts strings, keywords,
   nil (treated as empty), or arbitrary values via `str`. The returned
   string participates in the canonical UUID — small representation
   changes here produce different UUIDs, so this fn is FROZEN once the
   identity ns ships."
  ^String [scope]
  (cond
    (string? scope)  scope
    (keyword? scope) (subs (str scope) 1)
    (nil? scope)     ""
    :else            (str scope)))

(defn canonical-uuid
  "Compute the canonical UUID for a carto snippet identified by (qn, scope).

   Same `(qn, scope)` always yields the same UUID across re-scans, processes,
   and machines. KG edges keyed on this UUID survive content edits, file
   moves within the same ns, and embedder churn — only a true rename
   (qn change) or scope migration shifts the identity.

   Returns a `java.util.UUID`."
  ^UUID [qn scope]
  (let [qn-str    (str qn)
        scope-str (normalise-scope scope)
        name-str  (str qn-str "|" scope-str)
        nsp       (UUID/fromString carto-namespace-uuid)]
    (uuid-v5 nsp name-str)))

(defn canonical-id
  "String form of `canonical-uuid` — convenient for callers that store
   ids as strings (qdrant payloads, KG edges)."
  ^String [qn scope]
  (str (canonical-uuid qn scope)))

(defn canonical-id-for
  "The canonical id for `qn` under `project-id`, CANONICALIZING the spelling
   first — nil when either is blank, or on any resolution failure.

   Use this, not `canonical-id`, whenever the project-id came from stored data
   rather than from the caller. A row indexed under an absolute-path scope
   carries that path as its `:project-id`, and `(canonical-id qn \"/abs/path\")`
   is exactly the id that row already has — so comparing against it lets a
   non-canonical row vouch for itself. Canonicalizing first is what makes the
   comparison a real test of authority.

   `config/canonical-project-id` is resolved through its var at call time so
   this namespace keeps no load-time dependency on the config layer."
  [qn project-id]
  (when-not (or (str/blank? (str qn)) (str/blank? (str project-id)))
    (try
      (let [canon (if-let [f (requiring-resolve
                              'hive-carto.cartography.config/canonical-project-id)]
                    (f project-id)
                    project-id)]
        (canonical-id qn canon))
      (catch Throwable _ nil))))

;; =============================================================================
;; Canonical carto edge id
;; =============================================================================

(defn canonical-edge-uuid
  "Deterministic UUID for a structural KG edge keyed on
   (from, to, relation, scope, source-type). Same tuple yields the same
   UUID, so re-scans resolve to the existing edge (`:kg-edge/id` is
   `:db.unique/identity`) instead of appending a fresh row. `source-type`
   is part of the key so the macroexpand overlay tier and the AST tier
   for the same (from, to, relation) pair stay distinct edges.

   FROZEN once shipped — same contract as `canonical-uuid`.

   Returns a `java.util.UUID`."
  ^UUID [from to relation scope source-type]
  (let [name-str (str (normalise-scope from) "|"
                      (normalise-scope to) "|"
                      (normalise-scope relation) "|"
                      (normalise-scope scope) "|"
                      (normalise-scope source-type))
        nsp      (UUID/fromString carto-namespace-uuid)]
    (uuid-v5 nsp name-str)))

(defn canonical-edge-id
  "String form of `canonical-edge-uuid`."
  ^String [from to relation scope source-type]
  (str (canonical-edge-uuid from to relation scope source-type)))

(defn canonical-occurrence-edge-uuid
  "Deterministic UUID for one source occurrence of a structural KG edge.
   Keeps coordinate-bearing call edges distinct while leaving the frozen
   coordinate-less `canonical-edge-uuid` identity unchanged."
  ^UUID [from to relation scope source-type {:keys [file line col]}]
  (let [name-str (pr-str [:carto/edge-occurrence
                          (normalise-scope from)
                          (normalise-scope to)
                          (normalise-scope relation)
                          (normalise-scope scope)
                          (normalise-scope source-type)
                          (normalise-scope file)
                          (normalise-scope line)
                          (normalise-scope col)])
        nsp      (UUID/fromString carto-namespace-uuid)]
    (uuid-v5 nsp name-str)))

(defn canonical-occurrence-edge-id
  "String form of `canonical-occurrence-edge-uuid`."
  ^String [from to relation scope source-type occurrence]
  (str (canonical-occurrence-edge-uuid from to relation scope source-type occurrence)))

;; =============================================================================
;; Contracts (verify-ladder Rung 2)
;; =============================================================================

(def Scope
  "Scope input accepted by the canonical-id fns."
  [:maybe [:or :string :keyword]])

(def CanonicalId
  "String form of an RFC 4122 UUID."
  [:string {:min 36 :max 36}])

(def EdgeOccurrence
  "Required source coordinate tuple for occurrence-distinct edge identity."
  [:map [:file :string] [:line :int] [:col :int]])

(m/=> uuid-v5 [:=> [:cat :uuid :string] :uuid])

(m/=> canonical-uuid [:=> [:cat [:or :string :symbol :keyword] Scope] :uuid])

(m/=> canonical-id [:=> [:cat [:or :string :symbol :keyword] Scope] CanonicalId])

(m/=> canonical-edge-uuid [:=> [:cat Scope Scope Scope Scope Scope] :uuid])

(m/=> canonical-edge-id [:=> [:cat Scope Scope Scope Scope Scope] CanonicalId])

(m/=> canonical-occurrence-edge-uuid
      [:=> [:cat Scope Scope Scope Scope Scope EdgeOccurrence] :uuid])

(m/=> canonical-occurrence-edge-id
      [:=> [:cat Scope Scope Scope Scope Scope EdgeOccurrence] CanonicalId])
