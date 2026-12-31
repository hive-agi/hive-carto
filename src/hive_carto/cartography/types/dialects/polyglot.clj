(ns hive-carto.cartography.types.dialects.polyglot
  "The polyglot dialect: type nodes the tree-sitter tier already indexed.

   TypeScript interfaces, Go structs, Rust traits and their kin are ALREADY in
   the index with their kinds; what they lacked was a vocabulary saying they
   are types. This dialect supplies exactly that and nothing else — it does no
   parsing, because the engine already did it.

   Keyed on carto's PROMOTED form-type, never on the engine's label: promotion
   tags an entry `(name (:kind form))`, so a provider's label is gone before a
   row is indexed. A candidate's `:label` is read too and agrees for every kind
   that survives promotion, but no index row carries one.

   This is the seam an unsupported language arrives through — a grammar the
   engine ships plus one entry in the PROVIDER's `:label->kind`. A language
   whose types promote to an existing kind needs no change here at all."
  (:require [clojure.string :as str]
            [hive-carto.cartography.types.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def kind->type-kind
  "Carto's promoted form-type -> type kind.

   The keys are KINDS, not engine labels. `scan.polyglot.promote/form->entry`
   tags an entry with `(name (:kind form))`, so the label a provider reported
   is already gone by the time a row reaches the index: cbm's row-spec folds
   both `Struct` and `Enum` onto `:type`, and neither spelling is ever stored.

   Measured against a real Go scope — form-type \"struct\" and \"enum\" return
   zero rows there, while \"type\", \"interface\" and \"class\" carry all 378 of
   its type facts.

   Function, Method, Variable, Constant, Module, Macro, Channel, Route and
   Section are the provider's other promoted kinds, deliberately absent
   because they are not types."
  {"interface" :interface
   "class"     :class
   "type"      :type})

(defn- lookup
  "String -> type kind, or nil. Total: a non-string abstains."
  [s]
  (when (string? s)
    (get kind->type-kind (str/lower-case s))))

(defrecord PolyglotDialect []
  ports/ITypeDialect
  (dialect-id [_] :polyglot)
  (recognize [_ c]
    (when (map? c)
      (when-let [kind (or (lookup (:label c)) (lookup (:form-type c)))]
        {:dialect   :polyglot
         :type-kind kind
         :tier      :structural
         :qn        (:qn c)
         :name      (:name c)
         :ns        (:ns c)
         :lang      (:lang c)
         :file      (:file c)
         :line      (:line c)}))))

(defn dialect
  "A fresh polyglot dialect instance."
  []
  (->PolyglotDialect))
