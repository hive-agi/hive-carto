;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.patterns.system
  "Projects carto's structural library into hive-system.pattern: the
   :structural engine plus one Pattern per structural builtin, id :carto/<key>.

   Requiring this namespace registers both."
  (:require [clojure.string :as str]
            [hive-carto.cartography.patterns.builtin :as builtin]
            [hive-carto.cartography.patterns.engine :as engine]
            [hive-system.pattern.core :as pattern]
            [hive-system.pattern.schema :as ps]
            [malli.core :as m]))

(defn- render
  "Printer-stable EDN text for TEMPLATE."
  [template]
  (binding [*print-length* nil *print-level* nil *print-meta* false
            *print-namespace-maps* false *print-readably* true]
    (pr-str template)))

(defn ->pattern
  "The hive-system Pattern for a :structural library ENTRY."
  [{:keys [key description patterns]}]
  (cond-> #:pattern{:id     (keyword "carto" (name key))
                    :engine :structural
                    :expr   (str/join "\n" (map render patterns))}
    (seq description) (assoc :pattern/doc description)))

(m/=> ->pattern [:=> [:cat [:map [:key :keyword] [:patterns [:vector :any]]]] ps/Pattern])

(defn structural-patterns
  "Pattern values for every :structural entry in ENTRIES."
  [entries]
  (->> entries (filter (comp #{:structural} :kind)) (mapv ->pattern)))

(defn register!
  "Register the :structural engine and the projected library.
   Returns the Result of each pattern registration."
  []
  (pattern/register-engine! (engine/make-engine))
  (mapv pattern/register-pattern! (structural-patterns builtin/builtins)))

;; Registered at load, but never while AOT-compiling: the release compile
;; re-loads namespaces as it reaches them, so a protocol re-defined after the
;; engine loaded would make register-engine!'s engine-id call throw
;; `No implementation of method`. The AOT class's static initializer still
;; registers at runtime load, where *compile-files* is false.
(when-not *compile-files* (register!))
