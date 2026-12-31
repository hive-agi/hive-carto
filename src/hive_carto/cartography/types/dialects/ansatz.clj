(ns hive-carto.cartography.types.dialects.ansatz
  "The ansatz dialect: kernel definitions and proof obligations, the top rung.

   Recognition requires the head symbol's NAMESPACE to be an ansatz one. `defn`
   under the alias `a` is the whole signal, and without the namespace check
   every function in the codebase would be claimed as a kernel."
  (:require [hive-carto.cartography.types.candidate :as cand]
            [hive-carto.cartography.types.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def ansatz-namespaces
  "Head-symbol namespaces that mean ansatz."
  #{"a" "ansatz" "ansatz.core"})

(def head->kind
  "ansatz head name -> the kind of fact it states. `def` is deliberately absent:
   `a/def` is not part of the kernel surface and the alias is too common to
   claim a bare def on."
  {"defn"       :kernel
   "defkernel"  :kernel
   "defproof"   :proof
   "deftheorem" :theorem
   "defaxiom"   :axiom})

(defrecord AnsatzDialect []
  ports/ITypeDialect
  (dialect-id [_] :ansatz)
  (recognize [_ c]
    (when (map? c)
      (when-let [kind (and (contains? ansatz-namespaces (:head-ns c))
                           (get head->kind (:form-type c)))]
        (let [refs (when (:form c) (cand/form-symbols (:form c)))]
          (cond-> {:dialect   :ansatz
                   :type-kind kind
                   :tier      :proof
                   :qn        (:qn c)
                   :name      (:name c)
                   :ns        (:ns c)
                   :lang      (:lang c)
                   :file      (:file c)
                   :line      (:line c)}
            (seq refs) (assoc :references refs)))))))

(defn dialect
  "A fresh ansatz dialect instance."
  []
  (->AnsatzDialect))
