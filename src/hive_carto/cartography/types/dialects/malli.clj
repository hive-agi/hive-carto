(ns hive-carto.cartography.types.dialects.malli
  "The malli dialect: `m/=>` contracts and schema-vector definitions.

   Recognizes two constructs and refuses to guess at a third:

     contract  form-type \"=>\" — the `m/=>` spine. Visible in the INDEX as its
               own form-type, so this arm needs no source.
     schema    `(def Name [:head ...])` where :head is a known malli head.
               Needs the FORM: `(def X [:map ...])` and `(def x [:get \"/\" h])`
               are the same index row, and only the body tells them apart.

   A `(def X :string)` is a valid malli schema and is NOT recognized: a bare
   keyword body is indistinguishable from a keyword constant, and claiming it
   would make every `(def mode :fast)` a schema."
  (:require [clojure.string :as str]
            [hive-carto.cartography.types.candidate :as cand]
            [hive-carto.cartography.types.ports :as ports]))

;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(def schema-heads
  "Keywords that head a malli schema vector.

   This dialect's OWN business, not carto's: extending malli's vocabulary is an
   edit HERE, which is the point of the registry. A head outside this set makes
   the def abstain rather than be claimed."
  #{:map :map-of :vector :sequential :set :tuple :enum :maybe :and :or :not
    :fn := :=> :-> :cat :catn :alt :altn :orn :multi :merge :union :ref
    :schema :string :int :double :float :boolean :keyword :symbol :uuid
    :inst :any :nil :re :repeat :seqable :every :some :number :pos-int
    :neg-int :nat-int :char :bytes :decimal :ratio :qualified-keyword
    :qualified-symbol :simple-keyword :simple-symbol :vector-of :sequential-of})

(defn schema-vector?
  "True when `x` is a vector headed by a known malli head. Pure."
  [x]
  (and (vector? x) (contains? schema-heads (first x))))

(defn def-schema-body
  "The malli schema vector a `(def ...)` form binds, or nil. Pure.

   Skips the name and an optional docstring by scanning the tail for the first
   schema vector, so both `(def X [:map ...])` and `(def X \"doc\" [:map ...])`
   answer the same body."
  [form]
  (when (and (seq? form) (= 'def (first form)))
    (first (filter schema-vector? (drop 2 form)))))

(defn contract-subject
  "What an `m/=>` contract constrains, as \"ns/fn\", or nil. Pure.

   Two spellings answer the same subject: the FORM `(m/=> f schema)`, and the
   index's own qn for a contract, `ns/=>:f`."
  [{:keys [form ns name]}]
  (or (when (and (seq? form) (symbol? (second form)))
        (let [s (str (second form))]
          (cond (str/includes? s "/") s
                ns                    (str ns "/" s))))
      (when (and name ns (str/starts-with? name "=>:"))
        (str ns "/" (subs name 3)))))

(defn- fact [c kind extra]
  (merge {:dialect   :malli
          :type-kind kind
          :tier      :malli
          :qn        (:qn c)
          :name      (:name c)
          :ns        (:ns c)
          :lang      (:lang c)
          :file      (:file c)
          :line      (:line c)}
         extra))

(defrecord MalliDialect []
  ports/ITypeDialect
  (dialect-id [_] :malli)
  (recognize [_ c]
    (when (map? c)
      (if (= "=>" (:form-type c))
        (let [subj (contract-subject c)
              refs (when (:form c) (cand/form-symbols (:form c)))]
          (fact c :contract (cond-> {}
                              subj      (assoc :subject subj)
                              (seq refs) (assoc :references refs))))
        (when-let [body (def-schema-body (:form c))]
          (let [refs (cand/form-symbols body)]
            (fact c :schema (cond-> {} (seq refs) (assoc :references refs)))))))))

(defn dialect
  "A fresh malli dialect instance."
  []
  (->MalliDialect))
