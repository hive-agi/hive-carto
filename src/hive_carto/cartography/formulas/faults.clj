;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.faults
  "Formula render-time fault taxonomy: the closed FormulaFault sum type every
   `formulas.emit/render-ns` gate refuses with.

   A fault NEVER travels bare. `refuse` returns it INSIDE an `r/err` whose
   `:error` is the fault's `:adt/variant`, so the same value is simultaneously
   a hive-dsl error Result (`r/err?` true) and a FormulaFault that `adt-case`
   dispatches on. Result-only callers still fail closed; ADT-aware callers get
   compile-time exhaustiveness."
  (:require [hive-dsl.adt :refer [defadt]]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(declare formula-fault formula-fault?)

(defadt FormulaFault
  "One render-time fault raised by one `render-ns` gate. Closed sum type — any
   new variant ripples to `adt-case` consumers via compile-time exhaustiveness.

   :formula/unsafe-binding        caller bindings / adapter failed the safety
                                  gate; nothing was rendered.
   :formula/unsafe-render-target  a substituted :ns, :file or require target is
                                  not a legal namespace / project-relative path.
   :formula/invalid-method-schema a declared method schema does not compile
                                  against the formula's closed registry.
   :formula/unbound-for-each      a form-gen's :for-each key is ABSENT from
                                  bindings (an empty bound collection is
                                  legitimate and renders zero forms).
   :formula/unparsable            assembled source does not read.
   :formula/hygiene               assembled source carries namespace-qualified
                                  symbols the ns form does not justify.

   OUTSIDE this taxonomy: `emit.template/subst-vars` raises a bare
   :formula/unbound-var Result owned by another namespace, reaching `render-ns`
   through GATE 2 (`safe-target`) and GATE 4 (`resolve-require-ns`). It is
   still an `r/err` and still fails closed, but it carries NO FormulaFault —
   guard `adt-case` dispatch with `formula-fault?` / `fault-of`."
  [:formula/unsafe-binding        {:field keyword? :reason keyword?}]
  [:formula/unsafe-render-target  {:field keyword? :reason keyword?}]
  [:formula/invalid-method-schema {:schema any?}]
  [:formula/unbound-for-each      {:for-each keyword?}]
  [:formula/unparsable            {:ns string? :message string?}]
  [:formula/hygiene               {:ns string? :violations vector?}])

(def fault-variants
  "The closed FormulaFault variant set, as data."
  (:variants FormulaFault))

(defn refuse
  "Build FormulaFault `variant` from `data` and return it inside `r/err`.
   `:error` equals `variant`, so the refusal reads as an error to every
   Result-only caller AND as a FormulaFault to `adt-case`.
   Throws on an unknown variant: an unrecognised fault is never permissive."
  [variant data]
  (r/err variant (formula-fault variant data)))

(m/=> refuse [:=> [:cat :qualified-keyword :map]
              [:map [:error :qualified-keyword] [:adt/variant :qualified-keyword]]])

(defn fault-of
  "The FormulaFault carried by Result `res`, or nil when `res` carries none
   (e.g. the bare :formula/unbound-var error raised outside this taxonomy).
   nil means NO TAXONOMY FAULT — it is never a success signal: `res` keeps its
   own `:error` and its own `r/err?` verdict."
  [res]
  (when (formula-fault? res) res))

(m/=> fault-of [:=> [:cat :any] [:maybe :map]])
