;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.read-back-applicator
  "The read-back gate as a decorator over hive-shape's recipe applicator port
   (`hive-shape.recipe.apply/IApplicator`), so a recipe apply obeys the same
   rule as the rewrite planner: a patch may not turn a file that reads into
   one that does not.

   `->ReadBackApplicator` wraps ANY applicator (OCP: a new applicator is gated
   by wrapping it, nothing in hive-shape changes; LSP: it answers the port's
   own Result shapes). Collect: the file's current text. Promote:
   `read-back/gate-splice`, pure. Boundary: the inner applicator, called only
   when the gate passes. A refused patch answers an error Result carrying the
   refusal (:error :rewrite/unreadable or :rewrite/nested-reader-fn, :message
   :file :line :col), so the pipeline counts it under :failed and never under
   :applied, and the file is not touched by it."
  (:require [hive-dsl.result :as r]
            [hive-carto.carto-editing.read-back :as read-back]
            [hive-shape.nav :as shape-nav]
            [hive-shape.recipe.apply :as rapply]))

(def refusal-reasons
  "The patch refusals the gate answers, as the :error of the Result."
  #{:rewrite/unreadable :rewrite/nested-reader-fn :rewrite/splice-failed})

(defn refusal?
  "True when the apply Result `result` is a read-back gate refusal."
  [result]
  (contains? refusal-reasons (:error result)))

(defrecord ReadBackApplicator [inner]
  rapply/IApplicator
  (apply-patch! [_ {:keys [file] :as patch}]
    (let [source (shape-nav/read-source {:file file})
          gated  (read-back/gate-splice source patch)]
      (if (r/ok? gated)
        (rapply/apply-patch! inner patch)
        (assoc gated :file file))))
  (mutates? [_] (rapply/mutates? inner)))
