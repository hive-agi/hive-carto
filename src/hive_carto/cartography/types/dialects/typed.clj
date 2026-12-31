(ns hive-carto.cartography.types.dialects.typed
  "The Typed Clojure dialect: `t/defalias` type definitions and `t/ann`
   annotations.

   Recognition requires the head symbol's NAMESPACE to be a Typed Clojure one.
   `ann` and `defalias` are ordinary words; without the namespace check any
   library's `foo/ann` would be claimed as a type annotation.

   Source-only in practice: these forms produce no carto index entry, which is
   why the whole Typed Clojure surface of a scope reads as empty until the
   source leg runs."
  (:require [hive-carto.cartography.types.candidate :as cand]
            [hive-carto.cartography.types.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def typed-namespaces
  "Head-symbol namespaces that mean Typed Clojure."
  #{"t" "typed" "typed.clojure" "typed.clj" "clojure.core.typed"
    "cljs.core.typed"})

(def head->kind
  "Typed Clojure head name -> the kind of fact it states.

   An ALIAS defines a type; an ANNOTATION states the type of something defined
   elsewhere. The distinction is the whole value of the pair: a scope full of
   annotations and no aliases has published no vocabulary of its own."
  {"defalias"     :alias
   "ann"          :annotation
   "ann-form"     :annotation
   "ann-many"     :annotation
   "ann-protocol" :annotation
   "ann-datatype" :annotation
   "ann-record"   :annotation
   "ann-interface" :annotation})

(defrecord TypedDialect []
  ports/ITypeDialect
  (dialect-id [_] :typed-clojure)
  (recognize [_ c]
    (when (map? c)
      (when-let [kind (and (contains? typed-namespaces (:head-ns c))
                           (get head->kind (:form-type c)))]
        (let [refs (when (:form c) (cand/form-symbols (:form c)))]
          (cond-> {:dialect   :typed-clojure
                   :type-kind kind
                   :tier      :typed
                   :qn        (:qn c)
                   :name      (:name c)
                   :ns        (:ns c)
                   :lang      (:lang c)
                   :file      (:file c)
                   :line      (:line c)}
            (= :annotation kind) (assoc :subject (:qn c))
            (seq refs)           (assoc :references refs)))))))

(defn dialect
  "A fresh Typed Clojure dialect instance."
  []
  (->TypedDialect))
