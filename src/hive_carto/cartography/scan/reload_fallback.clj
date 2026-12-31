;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.reload-fallback
  "Pure wording for a swap seam that dropped its active instance back to the
   default because the instance no longer satisfies its reloaded protocol
   (scan.render.parser/current-parser, scan.cljel-addon/current-source).
   The seams own the effect (one warn through the hive-spi log port, emitted
   only by the caller whose compare-and-set! won); this namespace owns the
   message, so it is testable without a logger.")

(defn drop-warning
  "The warn line for SEAM (a keyword naming the swap seam) dropping INSTANCE,
   a stored value that no longer satisfies PROTOCOL-NAME (a string). Names the
   dropped instance's class so an operator can tell which addon's install a
   reload reverted. A nil instance renders as \"nil\"."
  [seam protocol-name instance]
  (str "carto " (name seam) ": active "
       (if (some? instance) (.getName (class instance)) "nil")
       " no longer satisfies " protocol-name
       " (protocol reloaded after it was built); reverted to the default."
       " Reinstall the custom instance to restore it."))
