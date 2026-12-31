(ns ^:typed.clojure hive-carto.cartography.typed-fail-fixture
  "Deliberately ill-typed fixture: return type violates the annotation."
  (:require [typed.clojure :as t]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(t/ann bad [t/Int :-> t/Str])
(defn bad [x] (inc x))
