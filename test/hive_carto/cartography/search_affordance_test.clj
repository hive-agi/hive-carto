;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.search-affordance-test
  "First-call param shapes recorded for structural-grep, multi-search and
   definition (agent-fit corpus-20261119b, an earlier bug report)
   resolve at the public boundary instead of being refused."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.handlers.multi-search :as hms]
            [hive-carto.cartography.multi-search :as ms]
            [hive-carto.cartography.search-queries :as sq]
            [hive-carto.cartography.handlers.structural :as structural]
            [hive-carto.cartography.param-alias :as param-alias]
            [hive-carto.cartography.tools :as tools]))

(def ^:private this-file
  (-> (io/file (or (some-> (io/resource "hive_carto/cartography/search_affordance_test.clj")
                           io/file .getParentFile .getParentFile .getParentFile .getParentFile)
                   (io/file "."))
               "src/hive_carto/cartography/param_guard.clj")
      .getCanonicalPath))

(defn- decode [result] (json/read-str (:text result) :key-fn keyword))

(defn- dispatch
  "Run PARAMS through the public boundary with a handler port that records the
   params it was handed. Answers [decoded-payload handed-params-or-nil]."
  [params]
  (let [seen (atom nil)]
    (binding [tools/*handler-of* (fn [_] (fn [p] (reset! seen p)
                                           {:type "text" :text "{\"ran\":true}"}))]
      [(decode (tools/handle-codebase-map params)) @seen])))

;; ---- structural-grep: :pattern / :query are routed, not refused ----------

(deftest identifier-text-pattern-becomes-a-name-filter
  (let [out (decode (structural/handle-structural-grep
                     {:file this-file :pattern "guard-command"}))]
    (is (nil? (:error out)))
    (is (= "name-pattern" (get-in out [:routed :to])))
    (is (= "regex" (get-in out [:routed :match-mode])))
    (is (some #(= "guard-command" (:name %)) (:matches out)))))

(deftest alternation-text-query-is-a-name-regex
  (let [out (decode (structural/handle-structural-grep
                     {:file this-file :query "check|canonical-key"}))]
    (is (nil? (:error out)))
    (is (= #{"check" "check-values" "canonical-key"}
           (set (map :name (:matches out)))))))

(defn- literal [s] {:name-pattern (str "\\Q" s "\\E") :match-mode "regex"})

(deftest keyword-text-names-its-last-segment
  (is (= (literal "turn-budget") (structural/name-route ":ling/turn-budget"))))

(deftest identifier-text-is-a-quoted-literal-substring
  (doseq [[in out] [["ReceivePayment(" "ReceivePayment("]
                    ["blank?" "blank?"]
                    ["a+b" "a+b"]
                    ["swap!*" "swap!*"]
                    ["my.ns/check" "check"]]]
    (testing in
      (is (= (literal out) (structural/name-route in))))))

(deftest only-explicit-regex-syntax-is-read-as-regex
  (is (= {:name-pattern "check|canonical-key" :match-mode "regex"}
         (structural/name-route "check|canonical-key")))
  (is (= {:name-pattern "^check$" :match-mode "regex"} (structural/name-route "^check$")))
  (is (= (literal "a(b|") (structural/name-route "a(b|"))
      "regex syntax that does not compile is read literally"))

(deftest a-plus-identifier-matches-itself
  (is (re-find (re-pattern (:name-pattern (structural/name-route "a+b"))) "xa+by"))
  (is (not (re-find (re-pattern (:name-pattern (structural/name-route "a+b"))) "aab"))))

(deftest a-question-mark-identifier-matches-only-itself-and-supersets
  (let [out (decode (structural/handle-structural-grep {:file this-file :pattern "blank?"}))
        re  (re-pattern (get-in out [:routed :name-pattern]))]
    (is (= ["blank?"] (mapv :name (:matches out))))
    (is (= "regex" (get-in out [:routed :match-mode])))
    (is (re-find re "x-blank?-y") "a superset name matches")
    (is (not (re-find re "blan")) "`?` is literal, not 'optional k'")
    (is (not (re-find re "blank")) "the `?` itself is required")))

(deftest a-qualified-name-finds-its-definition
  (let [out (decode (structural/handle-structural-grep
                     {:file this-file :pattern "hive-carto.cartography.param-guard/guard-command"}))]
    (is (= ["guard-command"] (mapv :name (:matches out))))))

(deftest sexp-pattern-runs-as-structural-search
  (let [out (decode (structural/handle-structural-grep
                     {:file this-file :pattern "(defn guard-command $$$)"}))]
    (is (nil? (:error out)))
    (is (= "structural-search" (:command out)))
    (is (= "structural-search" (get-in out [:routed :to])))
    (is (= 1 (:count out)))))

(deftest sexp-pattern-beside-a-form-filter-is-refused
  (doseq [[k v] [[:name-pattern "zzz"] [:form-type "defn"] [:arity 1] [:ns-pattern "a.b"]]]
    (testing k
      (let [out (decode (structural/handle-structural-grep
                         {:file this-file :pattern "(def ?n ?&b)" k v}))]
        (is (str/includes? (str (:error out)) (name k)))
        (is (nil? (:matches out)) "nothing was searched")))))

(deftest sexp-pattern-honours-limit
  (let [all (decode (structural/handle-structural-grep
                     {:file this-file :pattern "(def ?n ?&b)"}))
        one (decode (structural/handle-structural-grep
                     {:file this-file :pattern "(def ?n ?&b)" :limit 1}))]
    (is (< 1 (:total all)))
    (is (= 1 (:count one)))
    (is (= 1 (count (:matches one))))
    (is (= (:total all) (:total one)))
    (is (true? (:truncated? one)))
    (is (false? (:truncated? all)))))

(deftest structural-search-answer-is-data
  (let [a (structural/structural-search-answer {:file this-file :pattern "(defn check ?&b)"})]
    (is (map? a))
    (is (= "structural-search" (:command a)))
    (is (= 1 (:count a))))
  (testing "a missing path is a data error, reported once by the grep's own helper"
    (let [a (structural/structural-search-answer {:paths ["/qh3/missing"] :pattern "(f)"})]
      (is (str/includes? (:error a) "/qh3/missing"))
      (is (str/includes? (:error a) "not found on disk")))))

(deftest a-literal-name-uses-pattern-quote
  (is (= (java.util.regex.Pattern/quote "a\\Eb") (:name-pattern (structural/name-route "a\\Eb"))))
  (is (re-find (re-pattern (:name-pattern (structural/name-route "a.b"))) "xa.by"))
  (is (not (re-find (re-pattern (:name-pattern (structural/name-route "a.b"))) "axb"))))

(deftest a-blank-name-pattern-is-absent
  (is (= :name-pattern (:route (structural/classify-ast-param :pattern "f" {:name-pattern ""}))))
  (is (= :structural-search
         (:route (structural/classify-ast-param :pattern "(f)" {:name-pattern "" :form-type "  "})))))

(deftest segment-numbering-skips-the-callers-own-rest-names
  (let [wild #(structural/segment-wildcards (structural/coerce-pattern %))]
    (is (= '(f ?&rest1 ?&rest2) (wild "(f ?&rest1 $$$)")))
    (is (= '(f ?&rest2 (g ?&rest1 ?&rest3)) (wild "(f ?&rest2 (g $$$ ...))")))))

(defn- wild [text] (structural/segment-wildcards (structural/coerce-pattern text)))

(deftest segment-wildcard-spellings-become-segment-variables
  (is (= '(defn ->principal ?&rest1) (wild "(defn ->principal $$$)")))
  (is (= '(future ?&rest1) (wild "(future $$$)")))
  (is (= '(deftest ?&rest1) (wild "(deftest ...)")))
  (is (= '(ports/verify-source ?&rest1) (wild "(ports/verify-source $&)")))
  (is (= '(defn retryable-handler ?&rest1) (wild "(defn retryable-handler ?_*)")))
  (is (= '(f ?a) (wild "(f ?a)")))
  (is (= '(f ?&rest1 (g ?&rest2)) (wild "(f $$$ (g ...))")) "each segment is numbered"))

(deftest ast-grep-metavariables-become-captures
  (is (= '(f ?a ?b) (wild "(f $A $B)")))
  (is (= '(f "$$$" ?&rest1) (wild "(f \"$$$\" $$$)")) "string literals are left alone"))

(deftest an-unknown-dollar-variable-is-refused
  (let [out (decode (structural/handle-structural-grep {:file this-file :pattern "(f $1x)"}))]
    (is (str/includes? (str (:error out)) "$1x"))
    (is (str/includes? (str (:error out)) "?name"))))

(deftest prose-pattern-is-refused-with-runnable-calls
  (let [out (decode (structural/handle-structural-grep
                     {:file this-file :pattern "each call waits"}))]
    (is (str/includes? (:error out) "name-pattern="))
    (is (str/includes? (:error out) "multi-search query=\"each call waits\""))
    (is (str/includes? (:error out) "structural-search pattern="))
    (is (str/includes? (:error out) "Nothing was searched."))))

(deftest a-pattern-beside-an-explicit-name-pattern-is-refused
  (let [out (decode (structural/handle-structural-grep
                     {:file this-file :pattern "BeginTx" :name-pattern "check"}))]
    (is (str/includes? (:error out) "has no :pattern param"))))

(deftest pattern-and-query-together-are-refused
  (let [out (decode (structural/handle-structural-grep
                     {:file this-file :pattern "(defn fail-task! $$$)" :query "fail-task!"}))]
    (is (str/includes? (str (:error out)) ":pattern"))
    (is (str/includes? (str (:error out)) ":query"))
    (is (nil? (:matches out)) "nothing was searched")))

(deftest routed-is-never-read-from-the-caller
  (let [forged {:from "forged"}]
    (testing "a plain grep and a direct structural-search carry no :routed"
      (doseq [[f p] [[structural/handle-structural-grep {:name-pattern "check"}]
                     [structural/handle-structural-search {:pattern "(defn check ?&b)"}]]]
        (let [out (decode (f (assoc p :file this-file :routed forged)))]
          (is (nil? (:error out)))
          (is (seq (:matches out)))
          (is (not (contains? out :routed))))))
    (testing "a routed answer states the route it took, never the caller's"
      (doseq [p [{:pattern "check"} {:pattern "(defn check ?&b)"}]]
        (let [out (decode (structural/handle-structural-grep
                           (assoc p :file this-file :routed forged)))]
          (is (seq (:matches out)))
          (is (= "pattern" (get-in out [:routed :from]))))))))

(deftest routed-is-absent-when-nothing-was-routed
  (let [out (decode (structural/handle-structural-grep {:file this-file :name-pattern "check"}))]
    (is (not (contains? out :routed)))))

(deftest classify-ast-param-is-pure-data
  (is (= {:route :structural-search :pattern '(defn f ?&rest1)}
         (structural/classify-ast-param :pattern "(defn f $$$)" {})))
  (is (= {:route :name-pattern :name-pattern "\\Qf\\E" :match-mode "regex"}
         (structural/classify-ast-param :query "f" {})))
  (is (= :refuse (:route (structural/classify-ast-param :pattern "two words" {}))))
  (is (= :refuse (:route (structural/classify-ast-param :pattern "(f)" {:form-type "defn"}))))
  (is (= :refuse (:route (structural/classify-ast-param :pattern "(f $1x)" {}))))
  (is (= :refuse (:route (structural/classify-ast-param :pattern "f" {:name-pattern "g"})))))

;; ---- multi-search: :queries -----------------------------------------------

(deftest queries-is-an-accepted-multi-search-param
  (doseq [qs [["retry backoff" "rate limit"] "[\"retry backoff\", \"rate limit\"]"]]
    (testing (pr-str qs)
      (let [[out handed] (dispatch {:command "carto_multi_search" :scope "hive-carto"
                                    :queries qs :limit 10})]
        (is (nil? (:error out)))
        (is (some? handed) "the handler ran")))))

(deftest carto-search-with-queries-is-not-a-tag-search
  (let [[out handed] (dispatch {:command "carto_search" :scope "hive-carto"
                                :queries ["a" "b"]})]
    (is (nil? (:error out)))
    (is (some? handed))))

(deftest empty-queries-is-still-a-tag-search
  (doseq [qs [[] [""] "[]" ["  "]]]
    (testing (pr-str qs)
      (let [[out handed] (dispatch {:command "carto_search" :scope "hive-carto"
                                    :queries qs :pattern "(swap! ?a ?f)"})]
        (is (nil? handed) "nothing was searched")
        (is (some #{"pattern"} (:unknown-params out)))))))

(deftest the-guard-and-the-handlers-read-queries-alike
  (testing "unreadable array text carries no query, so pattern is still refused"
    (let [[out handed] (dispatch {:command "carto_search" :scope "hive-carto"
                                  :queries "[\"unclosed" :pattern "(swap! ?a ?f)"})]
      (is (nil? handed))
      (is (some #{"pattern"} (:unknown-params out)))))
  (testing "a plain query string is a query for carto_search as for multi-search"
    (doseq [cmd ["carto_search" "carto_multi_search"]]
      (let [[out handed] (dispatch {:command cmd :scope "hive-carto"
                                    :queries "retry backoff" :pattern "(swap! ?a ?f)"})]
        (is (nil? (:error out)) cmd)
        (is (some? handed) cmd))))
  (doseq [v [[] [""] "[]" "[\"unclosed" nil "  " ["a"] "a" "[\"a\"]"]]
    (is (= (boolean (seq (hms/request-queries {:queries v})))
           (sq/some-query? v))
        (pr-str v))))

(deftest coerce-queries-reads-every-recorded-spelling
  (is (= ["a" "b"] (hms/coerce-queries ["a" " b " "a" ""])))
  (is (= ["a" "b"] (hms/coerce-queries "[\"a\", \"b\"]")))
  (is (= ["one query"] (hms/coerce-queries "one query")))
  (is (= [] (hms/coerce-queries nil)))
  (is (= [] (hms/coerce-queries "[\"unclosed")) "unreadable array text carries no query")
  (is (= [] (hms/coerce-queries "[1 2]")) "non-string elements are dropped"))

(defn- recording-collectors
  "Collector leaves that record every call into `calls` (an atom of
   [leg params]). The semantic leg answers one hit per query plus one hit
   shared by every query; it fails for the query \"bad\"."
  [calls]
  {:tag-fn        (fn [p] (swap! calls conj [:tag p])
                    [{:qn "t/tagged" :file "t.clj" :line 1 :type "defn" :scope "s"}])
   :semantic-fn   (fn [{:keys [query] :as p}]
                    (swap! calls conj [:semantic p])
                    (when (= "bad" query) (throw (ex-info "embedder down" {})))
                    [{:qn (str "a/" query) :name query :score 0.5}
                     {:qn "a/shared" :name "shared" :score 0.9}])
   :structural-fn (fn [p] (swap! calls conj [:structural p]) [])
   :scope->dir-fn (fn [s] s)
   :kg-rank-fn    (fn [_] {})})

(defn- legs [calls leg] (filterv #(= leg (first %)) @calls))

(deftest each-query-is-searched-and-the-other-legs-run-once
  (let [calls (atom [])
        out   (ms/multi-search {:scopes ["s"] :queries ["x" "y"] :ns-pattern "t" :limit 10}
                               (recording-collectors calls))]
    ;; The (query, scope) pairs run concurrently on virtual threads (CWF-5),
    ;; so the stub sees them in completion order: assert which queries were
    ;; searched, once each, not the order they finished in.
    (is (= ["x" "y"] (sort (mapv (comp :query second) (legs calls :semantic)))))
    (is (= 1 (count (legs calls :tag))) "the tag leg runs once, not once per query")
    (is (= #{"a/x" "a/y" "a/shared" "t/tagged"} (set (map :qn (:results out)))))
    (is (= "a/shared" (:qn (first (filter #(= #{:embedding} (:sources %)) (:results out))))))
    (is (= {"x" 2 "y" 2} (:per-query out)))))

(deftest queries-are-capped-at-limit
  (let [out (ms/multi-search {:scopes ["s"] :queries ["x" "y" "z"] :limit 2}
                             (recording-collectors (atom [])))]
    (is (= 2 (count (:results out))))))

(deftest degradation-markers-survive-several-queries
  (let [calls (atom [])
        out   (ms/multi-search {:scopes ["s"] :queries ["bad" "bad2"] :limit 10}
                               (assoc (recording-collectors calls)
                                      :semantic-fn (fn [p] (swap! calls conj [:semantic p])
                                                     (throw (ex-info "embedder down" {})))))]
    (is (= [{:query "bad"} {:query "bad2"}]
           (mapv #(select-keys % [:query]) (filter #(= :semantic (:mode %)) (:errors out))))
        "one error per failed query, each naming it")
    (is (= 1 (count (legs calls :tag))) "the lexical fallback ran once")
    (is (= :lexical (get-in out [:fallback :mode])) "the fallback marker is kept")
    (is (contains? (:degraded out) :semantic))))

(deftest exact-name-survives-a-merge-in-either-order
  (let [plain {:qn "a/f" :scope "s" :sources #{:embedding} :embedding-score 0.4}
        exact (assoc plain :exact-name? true)]
    (is (true? (:exact-name? (ms/merge-two plain exact))))
    (is (true? (:exact-name? (ms/merge-two exact plain))))
    (is (= (ms/score-hit (ms/merge-two plain exact))
           (ms/score-hit (ms/merge-two exact plain))))))

(deftest more-than-the-query-cap-is-refused
  (let [qs  (mapv #(str "q" %) (range (inc hms/max-queries)))
        [_ handed] (dispatch {:command "carto_multi_search" :scope "hive-carto" :queries qs})]
    (is (some? handed) "the guard passes; the handler refuses")
    (let [res (decode (hms/handle-multi-search {:scope "hive-carto" :queries qs}))]
      (is (str/includes? (:error res) (str hms/max-queries)))
      (is (str/includes? (:error res) "Nothing was searched.")))))

;; ---- carto_definition: :symbol / :query carry the qn ------------------------

(deftest definition-symbol-and-query-fold-onto-qn
  (doseq [k [:symbol :query :name]]
    (testing k
      (is (= {:qn "my.ns/f"} (param-alias/fold-command-aliases "carto_definition" {k "my.ns/f"})))
      (let [[out handed] (dispatch {:command "carto_definition" :scope "hive-carto"
                                    k "hive-carto.cartography.param-guard/check"})]
        (is (nil? (:error out)))
        (is (= "hive-carto.cartography.param-guard/check" (:qn handed)))))))

(deftest definition-refuses-conflicting-names
  (doseq [extra [{:qn "a.b/f" :symbol "a.b/g"}
                 {:symbol "a.b/f" :query "a.b/g"}
                 {:function "a.b/f" :name "a.b/g"}]]
    (testing (pr-str extra)
      (let [[out handed] (dispatch (merge {:command "carto_definition" :scope "hive-carto"} extra))]
        (is (nil? handed) "nothing was resolved")
        (is (str/includes? (str (:error out)) "a.b/f"))
        (is (str/includes? (str (:error out)) "a.b/g")))))
  (testing "the same name under two keys is no conflict"
    (let [[out handed] (dispatch {:command "carto_definition" :scope "hive-carto"
                                  :qn "a.b/f" :symbol "a.b/f"})]
      (is (nil? (:error out)))
      (is (= "a.b/f" (:qn handed))))))

(deftest definition-handler-refuses-conflicting-names-directly
  (let [out (decode ((requiring-resolve 'hive-carto.cartography.handlers.kg-queries/handle-carto-definition)
                     {:qn "a.b/f" :function "a.b/g"}))]
    (is (str/includes? (str (:error out)) "different names"))))

(deftest definition-without-qn-names-the-call-to-make
  (let [out (decode (tools/handle-codebase-map
                     {:command "carto_definition" :scope "hive-carto"
                      :ns "hive-carto.cartography.write-target"}))]
    (is (str/includes? (:error out) "qn=\"my.ns/my-fn\""))
    (is (str/includes? (:error out) "carto ns namespace=\"hive-carto.cartography.write-target\""))))
