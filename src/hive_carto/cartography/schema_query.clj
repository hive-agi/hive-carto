;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.schema-query
  "Read the `:has-schema` satellite payload as a first-class answer.

   The payload has been carried on KG edges since SCHEMA-AA-5 —

     :kg-edge/relation       :has-schema
     :kg-edge/schema-head    \"=>\" | \"fdef\"   ; malli AND clojure.spec
     :kg-edge/schema-subject \"ns/fn\"          ; what it constrains
     :kg-edge/schema-text    \"(m/=> f [:=> ...])\"

   — and until now was reachable only by hand-written datalog, so the two
   questions a caller actually has (\"what is the contract of F?\", \"what is
   contracted here?\") had no command. This namespace is the pure half: it
   builds the query and shapes the rows. Nothing here runs it; the runner is
   injected, so every function below is testable without a store.

   Reads the index AS IT IS — no re-index. That is deliberate: the sibling
   half of [CARTO-SCHEMA-SEARCHABLE] makes schema DEFINITIONS filterable by
   form-type, which needs a scan-time change and a re-index, and it belongs
   behind the dialect registry [CARTO-TYPE-DIALECT-REGISTRY] rather than in
   front of it."
  (:require [clojure.string :as str]
            [hive-carto.candidate.contract-density :as density]))

(def contracts-query
  "Datalog for every `:has-schema` edge carrying a full payload.

   Scoping is NOT expressed here: `query.datalog/query-carto-datalog` appends
   the in-scope constraint for every entity bound in a `:kg-edge/*` datom, so
   naming the scope twice would be two definitions of one filter."
  '[:find ?head ?subject ?text
    :where
    [?e :kg-edge/relation :has-schema]
    [?e :kg-edge/schema-head ?head]
    [?e :kg-edge/schema-subject ?subject]
    [?e :kg-edge/schema-text ?text]])

(defn ->contract
  "Datalog row -> a contract map. Pure.

   Every contract says WHO wrote it. `:provenance` is :declared (a human's own
   `m/=>`) or :inferred (installed by mallify or another provider, read through
   the same `contract-density` classifier the density report uses, so the two
   gauges cannot disagree), and an inferred contract is also `:provisional?
   true`. A text the classifier cannot read carries no `:provenance` rather
   than a guessed one."
  [[head subject text]]
  (let [prov (let [ps (vals (density/contract-provenance text))]
               (cond
                 (empty? ps)            nil
                 (some #{:declared} ps) :declared
                 :else                  :inferred))]
    (cond-> {:head    head
             :subject subject
             :text    text}
      prov               (assoc :provenance prov)
      (= :inferred prov) (assoc :provisional? true))))

(defn subject-ns
  "\"ns/fn\" -> \"ns\", or nil when the subject carries no namespace. Pure.

   Splits through `symbol`, i.e. by Clojure's OWN reading, rather than by
   scanning for a slash. Two cases make that the difference between right and
   wrong: `acme.core//` is the fn NAMED `/` (last-slash scanning yields
   \"acme.core/\"), and `a/b/c` splits at the FIRST slash, not the last."
  [subject]
  (when (and (string? subject) (not (str/blank? subject)))
    (let [ns* (try (namespace (symbol subject)) (catch Exception _ nil))]
      (when-not (str/blank? ns*) ns*))))

(defn matches?
  "True when `contract` satisfies the caller's filters. Pure.

   `:qn` is EXACT on the subject — a contract is attached to one fn, and a
   prefix match there would answer about a different fn that happens to share
   a name prefix. `:ns-pattern` is a namespace PREFIX, matching how every
   other carto read reads that param."
  [{:keys [qn ns-pattern head]} contract]
  (and (or (str/blank? qn)         (= qn (:subject contract)))
       (or (str/blank? ns-pattern) (some-> (subject-ns (:subject contract))
                                           (str/starts-with? ns-pattern)))
       (or (str/blank? head)       (= head (:head contract)))))

(defn by-head
  "Contracts -> {head count}. Pure. Names WHICH dialect carried each one, so a
   scope with clojure.spec fdefs beside malli contracts reads as two numbers
   rather than one total that hides the split."
  [contracts]
  (reduce (fn [m {:keys [head]}] (update m head (fnil inc 0))) {} contracts))

(defn provenance-summary
  "How many of `contracts` are :declared and how many :inferred, plus a hint
   when any is inferred. Same vocabulary as the density report, so the two
   gauges read the same. Pure."
  [contracts]
  (let [freq     (frequencies (keep :provenance contracts))
        declared (get freq :declared 0)
        inferred (get freq :inferred 0)]
    (cond-> {:declared declared :inferred inferred}
      (pos? inferred)
      (assoc :hint (str inferred " inferred contract(s) are PROVISIONAL: "
                        "machine-written, not a human's word. See "
                        "`contract density :with-inferable? true`.")))))

(defn project
  "Rows + filters -> the command's answer. Pure.

   `:count` is the number of contracts that MATCHED, before `:limit` truncates
   the listing — a truncated list beside a full count is how a caller knows to
   narrow, and reporting the truncated length as the count would hide it.

   `:provenance-summary` carries the declared/inferred split of what MATCHED,
   so the caller never has to count rows to learn a scope is mostly stubs."
  [rows {:keys [limit] :as filters}]
  (let [matched (into [] (comp (map ->contract) (filter #(matches? filters %)))
                     rows)
        limit*  (or limit 100)
        shown   (vec (take limit* matched))]
    (cond-> {:count     (count matched)
             :by-head   (by-head matched)
             :provenance-summary (provenance-summary matched)
             :contracts shown}
      (< (count shown) (count matched))
      (assoc :truncated? true
             :hint (str "showing " (count shown) " of " (count matched)
                        " — raise :limit or narrow with :qn / :ns-pattern")))))
