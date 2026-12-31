;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.resolve
  "The late-binding floor: resolve a fully-qualified symbol, or answer nil.

   A LEAF — it requires only `hive-dsl.result`, so every namespace that reaches
   an optional collaborator by symbol can project through it without acquiring
   a dependency. That is the whole point: the namespaces doing late binding are
   precisely the ones that must stay decoupled, and a shared helper is only
   usable by them if it costs nothing to require."
  (:require [hive-dsl.result :refer [rescue]]))

(defn try-resolve
  "Fully-qualified symbol -> its Var, or nil. Never throws.

   `rescue` catches ANY Throwable, and that is load-bearing rather than
   defensive: `requiring-resolve` on a namespace whose transitive deps are
   absent throws `NoClassDefFoundError`, which is an Error, not an Exception.
   A guard written as `(catch Exception _ nil)` or `(guard Exception ...)`
   therefore lets exactly the optional-dependency case escape — the one case
   this helper exists to absorb."
  [sym]
  (rescue nil (requiring-resolve sym)))
