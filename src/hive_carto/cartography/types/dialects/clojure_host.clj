(ns hive-carto.cartography.types.dialects.clojure-host
  "The Clojure host-type dialect: the type-ish constructs Clojure itself has.

   A protocol, a record and a deftype ARE the type vocabulary of a Clojure
   codebase, and leaving them out would make a scope full of protocols report
   as having no types at all. Reports tier :structural: these are declarations
   the reader can see, not contracts anything checks."
  (:require [hive-carto.cartography.types.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def head->kind
  "Clojure head name -> kind. Keyed on the head NAME only, since these are
   clojure.core and appear unqualified."
  {"defprotocol"  :protocol
   "definterface" :interface
   "defrecord"    :record
   "deftype"      :type
   "defstruct"    :record
   "defmulti"     :dispatch})

(defrecord ClojureHostDialect []
  ports/ITypeDialect
  (dialect-id [_] :clojure-host)
  (recognize [_ c]
    (when (map? c)
      (when-let [kind (and (nil? (:head-ns c))
                           (get head->kind (:form-type c)))]
        {:dialect   :clojure-host
         :type-kind kind
         :tier      :structural
         :qn        (:qn c)
         :name      (:name c)
         :ns        (:ns c)
         :lang      (:lang c)
         :file      (:file c)
         :line      (:line c)}))))

(defn dialect
  "A fresh Clojure host-type dialect instance."
  []
  (->ClojureHostDialect))
