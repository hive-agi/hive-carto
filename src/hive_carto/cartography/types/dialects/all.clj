(ns hive-carto.cartography.types.dialects.all
  "The built-in dialect chain and its installer.

   ORDER IS PRECEDENCE. The chain is folded first-match, so a notation that
   another dialect could also claim must come first. The two orderings that
   carry weight:

     malli before clojure-spec   both answer on a `def`; malli's arm needs a
                                 malli-headed body, spec's needs an `s/` head,
                                 so they cannot both claim one form — the order
                                 is what makes that provable rather than lucky.
     clojure-host before polyglot  `interface` reaches both. A Clojure
                                 `definterface` is a host type, not an engine
                                 row, and reporting it as polyglot would
                                 attribute a Clojure form to the foreign tier.

   `install!` runs at load, unconditionally: a reload re-defines ITypeDialect
   and every instance the registry holds stops satisfying it, so re-installing
   is the repair rather than a duplicate."
  (:require [hive-carto.cartography.types.dialects.ansatz :as ansatz]
            [hive-carto.cartography.types.dialects.clojure-host :as host]
            [hive-carto.cartography.types.dialects.hive-schemas :as hive-schemas]
            [hive-carto.cartography.types.dialects.malli :as malli]
            [hive-carto.cartography.types.dialects.polyglot :as polyglot]
            [hive-carto.cartography.types.dialects.spec :as spec]
            [hive-carto.cartography.types.dialects.typed :as typed]
            [hive-carto.cartography.types.registry :as registry]
            [hive-carto.cartography.types.dialects.lang-tier :as lang-tier]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(defn default-dialects
  "Fresh instances of the built-in dialects, in precedence order.

   lang-tier sits before polyglot: a foreign declaration carrying its tier's
   contract is a function, which polyglot never claims, so the two cannot
   collide; the order records that a tier's own statement outranks a kind
   read off an engine row."
  []
  [(malli/dialect)
   (spec/dialect)
   (typed/dialect)
   (ansatz/dialect)
   (hive-schemas/dialect)
   (host/dialect)
   (lang-tier/dialect)
   (polyglot/dialect)])

(defn install!
  "Install the built-in chain. Returns the registered ids in order."
  []
  (registry/install! (default-dialects)))

;; Not while AOT-compiling. The release compile runs (compile ns) for every
;; namespace in turn, and compile RE-LOADS a namespace already loaded, so the
;; protocol can be re-defined under records loaded before it; installing them
;; then throws `No implementation of method`. The chain is runtime state; the
;; AOT class's static initializer still runs this at load, where
;; *compile-files* is false.
(when-not *compile-files* (install!))
