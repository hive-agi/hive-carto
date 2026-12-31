;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.schema-query-test
  "Contract for the `schema` command.

   The pure half (`schema-query`) is exercised directly; the boundary
   (`handlers.schema`) runs against an INJECTED datalog runner, so nothing
   here needs a store or an index.

   What is worth pinning below what a schema can state:
     - :qn is EXACT and :ns-pattern is a PREFIX, and they mean different
       things — a prefix on :qn would answer about a neighbouring fn
     - :count is the FULL match count even when :limit truncates the listing,
       because a truncated list reported as the whole answer is how a caller
       concludes a namespace has fewer contracts than it does
     - malli and clojure.spec are both carried, and :by-head keeps them apart
     - a failed query is an error envelope, never an empty result that reads
       like an uncontracted scope"
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.schema :as h]
            [hive-carto.cartography.schema-query :as sq]
            [hive-carto.cartography.tools :as tools]))

(def ^:private rows
  [["=>"   "acme.core/parse"     "(m/=> parse [:=> [:cat :string] :map])"]
   ["=>"   "acme.core/render"    "(m/=> render [:=> [:cat :map] :string])"]
   ["=>"   "acme.util/slug"      "(m/=> slug [:=> [:cat :string] :string])"]
   ["fdef" "acme.legacy/coerce"  "(s/fdef coerce :args (s/cat :x any?))"]])

(defn- runner
  "A datalog runner answering `rows`, recording the spec it was handed."
  ([] (runner rows))
  ([rs] (let [seen (atom nil)]
          [seen (fn [spec] (reset! seen spec) {:success true :results rs})])))

;; ---------------------------------------------------------------------------
;; Pure — row shaping
;; ---------------------------------------------------------------------------

(deftest a-row-becomes-a-contract
  (testing "a hand-written contract reads :declared and is not provisional"
    (is (= {:head "=>" :subject "acme.core/parse"
            :text "(m/=> parse [:=> [:cat :string] :map])"
            :provenance :declared}
           (sq/->contract (first rows)))))
  (testing "an inferred one reads :inferred and is flagged PROVISIONAL"
    (let [r (sq/->contract
             ["=>" "acme.core/parse"
              "(m/=> parse [:=> {:provenance/kind :inferred-static} [:cat :any] :any])"])]
      (is (= :inferred (:provenance r)))
      (is (true? (:provisional? r))))))

(deftest subject-ns-splits-the-way-clojure-reads-a-symbol
  (is (= "acme.core" (sq/subject-ns "acme.core/parse")))
  (testing "the fn NAMED / — scanning for the last slash would say acme.core/"
    (is (= "acme.core" (sq/subject-ns "acme.core//"))))
  (testing "the split is at the FIRST slash, not the last"
    (is (= "a" (sq/subject-ns "a/b/c"))))
  (testing "no namespace is nil, not the empty string"
    (is (nil? (sq/subject-ns "bare")))
    (is (nil? (sq/subject-ns "/leading")))
    (is (nil? (sq/subject-ns "")))
    (is (nil? (sq/subject-ns nil)))))

;; ---------------------------------------------------------------------------
;; Pure — the filters, and the difference between them
;; ---------------------------------------------------------------------------

(deftest qn-is-exact-and-ns-pattern-is-a-prefix
  (let [all (mapv sq/->contract rows)]
    (testing ":qn matches one subject exactly"
      (is (= ["acme.core/parse"]
             (mapv :subject (filter #(sq/matches? {:qn "acme.core/parse"} %) all)))))
    (testing "and does NOT prefix-match a neighbour"
      (is (empty? (filter #(sq/matches? {:qn "acme.core/pars"} %) all))
          "a prefix on :qn would answer about a different fn"))
    (testing ":ns-pattern is a prefix over the namespace"
      (is (= ["acme.core/parse" "acme.core/render"]
             (mapv :subject (filter #(sq/matches? {:ns-pattern "acme.core"} %) all))))
      (is (= 4 (count (filter #(sq/matches? {:ns-pattern "acme"} %) all))
             ) "a shorter prefix widens the match"))
    (testing "absent filters match everything"
      (is (= 4 (count (filter #(sq/matches? {} %) all))))
      (is (= 4 (count (filter #(sq/matches? {:qn "" :ns-pattern nil} %) all)))))))

(deftest head-selects-the-dialect
  (let [all (mapv sq/->contract rows)]
    (is (= ["acme.legacy/coerce"]
           (mapv :subject (filter #(sq/matches? {:head "fdef"} %) all))))
    (is (= 3 (count (filter #(sq/matches? {:head "=>"} %) all))))))

;; ---------------------------------------------------------------------------
;; Pure — the projection
;; ---------------------------------------------------------------------------

(deftest by-head-keeps-the-dialects-apart
  (is (= {"=>" 3 "fdef" 1} (:by-head (sq/project rows {}))))
  (testing "a total alone would hide that a scope mixes malli and spec"
    (is (= 4 (:count (sq/project rows {}))))))

(deftest count-is-the-FULL-match-count-even-when-the-listing-is-capped
  (let [out (sq/project rows {:limit 2})]
    (is (= 4 (:count out)) "the answer to 'how many', not 'how many shown'")
    (is (= 2 (count (:contracts out))))
    (is (true? (:truncated? out)))
    (is (str/includes? (:hint out) "2 of 4")))
  (testing "an untruncated answer carries no truncation noise"
    (let [out (sq/project rows {:limit 100})]
      (is (nil? (:truncated? out)))
      (is (nil? (:hint out))))))

(deftest filters-compose
  (let [out (sq/project rows {:ns-pattern "acme" :head "=>"})]
    (is (= 3 (:count out)))
    (is (= {"=>" 3} (:by-head out)))))

(deftest no-match-is-an-empty-answer-not-an-error
  (let [out (sq/project rows {:qn "nothing/here"})]
    (is (= 0 (:count out)))
    (is (= [] (:contracts out)))
    (is (= {} (:by-head out)))))

;; ---------------------------------------------------------------------------
;; Boundary — injected runner, no store
;; ---------------------------------------------------------------------------

(defn- text [result] (:text result))

(defn- answer
  "Parse the JSON envelope. Asserting on the raw string is brittle: JSON
   escapes `/` as `\\/`, so a literal \"ns/fn\" never matches."
  [result]
  (json/read-str (text result) :key-fn keyword))

(deftest the-boundary-scopes-the-query-and-names-the-scope-back
  (let [[seen run] (runner)
        out (answer (h/handle-schema* run {"scope" "acme" "qn" "acme.core/parse"}))]
    (is (= sq/contracts-query (:datalog @seen)))
    (is (= "acme" (:scope @seen)) "the runner appends the in-scope constraint")
    (is (= "schema" (:command out)))
    (is (= "acme.core/parse" (:qn out)))
    (is (= 1 (:count out)))
    (is (= ["acme.core/parse"] (mapv :subject (:contracts out))))))

(deftest a-failed-query-is-an-error-envelope-not-an-empty-scope
  ;; The failure mode this branch prevents: a store error rendering as
  ;; {:count 0}, which reads exactly like a scope with no contracts.
  (let [out (h/handle-schema* (fn [_] {:success false :error "slot unavailable"})
                              {"scope" "acme"})]
    (is (str/includes? (text out) "\"error\""))
    (is (str/includes? (text out) "slot unavailable"))
    (is (not (str/includes? (text out) "\"count\":0")))))

(deftest an-empty-answer-points-at-what-to-do-next
  ;; It still points at a next step — but WHICH step depends on whether the
  ;; zero is about the code or about the index, which an empty query alone
  ;; cannot tell. The scope's own satellite rows are what decides.
  (testing "no satellite rows at all: the next step is a scan, not a contract"
    (let [out (h/handle-schema* (fn [_] {:success true :results []})
                                {"scope" "acme" "qn" "acme.core/absent"})]
      (is (str/includes? (text out) "\"count\":0"))
      (is (str/includes? (text out) "never-scanned"))
      (is (str/includes? (text out) "carto scan"))
      (testing "and it does NOT claim the fn is merely uncontracted"
        (is (not (str/includes? (text out) "uncontracted rather than"))))))
  (testing "the scope HAS contracts, so an empty filtered answer really is a
            statement about the code, and points at the uncontracted queue"
    (let [rows [["=>" "acme.core/present" "(m/=> present [:=> [:cat :int] :int])"]]
          out  (h/handle-schema* (fn [_] {:success true :results rows})
                                 (fn [_] {:degraded? false})
                                 {"scope" "acme" "qn" "acme.core/absent"})]
      (is (str/includes? (text out) "\"count\":0"))
      (is (str/includes? (text out) "uncontracted rather than"))
      (is (str/includes? (text out) "contract-density")))))

(deftest the-limit-reaches-the-projection-not-the-store-query
  ;; The datalog must fetch the scope's contracts; :limit caps what is SHOWN.
  ;; Pushing :limit into the query would make :count wrong.
  (let [[seen run] (runner)
        out (answer (h/handle-schema* run {"scope" "acme" "limit" 1}))]
    (is (= 10000 (:limit @seen)) "the store read is not capped by the caller's :limit")
    (is (= 4 (:count out)))
    (is (= 1 (count (:contracts out))))
    (is (true? (:truncated? out)))))

;; ---------------------------------------------------------------------------
;; Registered in every single-source table
;; ---------------------------------------------------------------------------

(deftest the-command-is-registered-everywhere-it-must-be
  (let [cmds (get-in tools/tool-def [:inputSchema :properties "command" :enum])]
    (testing "the dispatcher accepts it, so the schema :enum and help list it"
      (is (some #{"schema"} cmds)))
    (testing "it is documented, so it never shows up as :undocumented"
      (is (contains? (:usage @(resolve 'hive-carto.cartography.tools/help-text))
                     "schema")))
    (testing "and it is NOT gated as an index write — it only reads"
      (is (not (contains? @(resolve 'hive-carto.cartography.tools/index-commands)
                          "schema"))))))
