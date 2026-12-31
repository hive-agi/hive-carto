(ns ^:typed.clojure hive-carto.cartography.certificate-typed-demo
  "Rung-3 exemplar over PRODUCTION code: calls the real certificate algebra
   under the typed-anns seam. Green iff typed-anns was checked first."
  (:require [typed.clojure :as t]
            [hive-carto.cartography.verify.certificate :as cert]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(t/ann weakest-of [:-> t/Kw])
(defn weakest-of []
  (cert/meet-tier :typed :structural))

(t/ann sum-verdict [:-> t/Kw])
(defn sum-verdict []
  (cert/combine-verdict :proven :refuted))

(t/ann folded [:-> hive-carto.cartography.typed-anns/Cert])
(defn folded []
  (cert/certify-all [cert/identity-certificate cert/identity-certificate]))
