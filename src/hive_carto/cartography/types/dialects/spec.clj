(ns hive-carto.cartography.types.dialects.spec
  "The clojure.spec dialect: `s/fdef` contracts and `s/def` registry entries.

   Reports tier :malli. The shared ladder names its contract rung after malli
   because malli seeded it; an fdef is evidence at that SAME rung, and minting
   a parallel :spec tier would split one rung into two that no ladder orders.

   `(s/def ::x ...)` names its subject with an auto-resolved keyword. Source is
   read WITHOUT the file's namespace bound, so `::x` carries the reader's
   namespace, not the file's — the subject is reported as written and the qn is
   left nil rather than asserted wrongly."
  (:require [hive-carto.cartography.types.candidate :as cand]
            [hive-carto.cartography.types.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def spec-namespaces
  "Head-symbol namespaces that mean clojure.spec."
  #{"s" "spec" "clojure.spec.alpha" "cljs.spec.alpha"})

(defn- subject-str
  "The written form of what the spec form names, or nil. Pure."
  [form]
  (let [x (second form)]
    (when (or (symbol? x) (keyword? x)) (str x))))

(defn- fact [c kind extra]
  (merge {:dialect   :clojure-spec
          :type-kind kind
          :tier      :malli
          :qn        (:qn c)
          :name      (or (:name c) (some-> (:form c) subject-str))
          :ns        (:ns c)
          :lang      (:lang c)
          :file      (:file c)
          :line      (:line c)}
         extra))

(defrecord SpecDialect []
  ports/ITypeDialect
  (dialect-id [_] :clojure-spec)
  (recognize [_ c]
    (when (map? c)
      (let [ft   (:form-type c)
            hns  (:head-ns c)
            form (:form c)
            refs (when form (cand/form-symbols form))
            with (fn [m] (cond-> m (seq refs) (assoc :references refs)))]
        (cond
          (= "fdef" ft)
          (fact c :contract (with (cond-> {}
                                    (some-> form subject-str)
                                    (assoc :subject (subject-str form)))))

          (and (= "def" ft) (contains? spec-namespaces hns))
          (fact c :schema (with {}))

          :else nil)))))

(defn dialect
  "A fresh clojure.spec dialect instance."
  []
  (->SpecDialect))
