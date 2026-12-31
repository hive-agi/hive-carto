(ns ^:typed.clojure hive-carto.cartography.types.ports
  "ITypeDialect — the port for ONE type/schema notation.

   A dialect is asked about a NORMALIZED candidate and answers a TypeFact when
   the candidate is a type-ish construct in its own notation, or nil when it is
   not its business. Adding a language means registering a dialect; no core
   namespace is edited.

   LSP contract, binding on every implementation:

     1. TOTAL. `recognize` answers a TypeFact or nil for ANY input, including
        nil and a map missing every key. It never throws.
     2. PURE. No I/O, no clock, no registry mutation, no dependence on how
        many times it has been called.
     3. STABLE ID. `dialect-id` is a constant keyword for the life of the
        instance and unique across the registry.
     4. NO DEFAULT CLAIM. Answering a TypeFact asserts that :type-kind and
        :tier describe THIS candidate. A dialect that cannot tell abstains
        with nil rather than guessing, because the fold takes the FIRST
        answer and a guess silently outranks the dialect that knew.

   Implement with a record carrying per-dialect config; register in
   hive-carto.cartography.types.registry for ordered first-match dispatch.")

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defprotocol ITypeDialect
  (dialect-id [this]
    "Stable keyword id of this dialect.")
  (recognize [this candidate]
    "TypeCandidate -> TypeFact | nil. Total and pure; never throws."))
