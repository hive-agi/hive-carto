(ns hive-carto.cartography.structural-search-test
  "Trifecta for structural-search observability hint.

   RED phase: before 20260417022055-05a15c8f fix, explain-pattern does not
   exist and handler returns no :hint on zero matches. Every test here
   should fail until explain-pattern + handler wiring land."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.cartography.structural-search :as s]))

(deftest explain-pattern-list-with-head-symbol
  (testing "str pattern arity mismatch surfaces head + arg-count"
    (let [hint (s/explain-pattern '(str ?a ?b ?c ?d))]
      (is (string? hint))
      (is (pos? (count hint)))
      (is (str/includes? hint "str"))
      (is (str/includes? hint "4"))))

  (testing "defn pattern lists head + expected arg-count"
    (let [hint (s/explain-pattern '(defn ?name _))]
      (is (str/includes? hint "defn"))
      (is (str/includes? hint "2")))))

(deftest explain-pattern-scalar
  (testing "scalar keyword pattern flagged as exact-equality"
    (let [hint (s/explain-pattern :keyword-scalar)]
      (is (string? hint))
      (is (or (str/includes? hint "scalar")
              (str/includes? hint "equality"))))))

(deftest explain-pattern-non-symbol-head
  (testing "list whose head is not a symbol omits arity diagnostic but still returns a string"
    (let [hint (s/explain-pattern '((f) ?a))]
      (is (string? hint))
      (is (pos? (count hint))))))

(deftest explain-pattern-wildcard-head
  (testing "wildcard head cannot anchor arity diagnostic"
    (let [hint (s/explain-pattern '(?head ?a ?b))]
      (is (string? hint))
      (is (str/includes? hint "wildcard")))))

;; -----------------------------------------------------------------------------
;; Wiring tests — exercised against a synthetic file to prove the handler
;; response gains :hint only when count=0.
;; -----------------------------------------------------------------------------

(def ^:private sample-src
  (str "(ns demo)\n"
       "(defn greet [name] (str \"Hello, \" name))\n"
       "(defn shout [m] (.toUpperCase m))\n"))

(deftest search-source-zero-hits-with-wrong-arity
  (testing "arity mismatch on str returns empty hits (sanity — matcher is fixed-arity)"
    (let [hits (@#'s/search-source sample-src '(str ?a ?b ?c ?d))]
      (is (empty? hits)))))

(deftest search-source-positive-hit
  (testing "matching arity on str yields a hit"
    (let [hits (@#'s/search-source sample-src '(str ?a ?b))]
      (is (seq hits))
      (is (= "(str \"Hello, \" name)" (:match-str (first hits)))))))

;; ============================================================================
;; Matcher elements — `(?re "…")` / `(?pred name)`
;;
;; The prefix rules these unblock had NO enforcement before: an earlier design decision ("an addon must never require hive-mcp") needs to
;; match hive-mcp.* inside a require vector, and the scalar branch could only
;; name an EXACT symbol.
;; ============================================================================

(def ^:private addon-src
  (str "(ns acme.addon\n"
       "  (:require [hive-mcp.tools.cli :refer [make-cli-handler]]\n"
       "            [hive-carto.cartography.scan :as scan]\n"
       "            [hive-contracts.ports :as ports]))\n"))

(def ^:private vec-require-pat
  '(:require ?&before [(?re "^hive-mcp[.$]" ?host) ?&opts] ?&after))

(def ^:private bare-require-pat
  '(:require ?&before (?re "^hive-mcp[.$]" ?host) ?&after))

(deftest re-matcher-finds-a-prefix-the-scalar-branch-cannot
  (testing "the axiom's own shape: a require naming the HOST"
    (let [hits (@#'s/search-source addon-src vec-require-pat)]
      (is (= 1 (count hits)))
      (is (str/includes? (:match-str (first hits)) "hive-mcp.tools.cli"))))

  (testing "a BARE symbol require is caught too"
    (let [src "(ns a (:require hive-mcp.bare.thing))"]
      (is (= 1 (count (@#'s/search-source src bare-require-pat))))))

  (testing "and does NOT fire on a sibling library"
    (is (empty? (@#'s/search-source
                 addon-src
                 '(:require ?&before [(?re "^hive-knowledge\\.") ?&opts] ?&after))))))

(deftest the-rule-is-anchored-on-require-not-on-the-prefix-alone
  ;; Both learned from the first fleet run, which reported 3692 "violations".
  (testing "a STRING that merely contains the text is not a require"
    (is (empty? (@#'s/search-source
                 "(def msg [\"hive-mcp.extensions.registry not on classpath\"])"
                 vec-require-pat))))
  (testing "hive-mcp requiring its OWN namespaces is the host, not a violation"
    ;; Excluded when the rule is APPLIED (the host repo is skipped), but the
    ;; anchoring is what keeps the pattern from firing on arbitrary vectors.
    (is (empty? (@#'s/search-source
                 "(def internal [hive-mcp.embeddings.config :as cfg])"
                 vec-require-pat)))))

(deftest re-matcher-captures-which-namespace-tripped-the-rule
  ;; A finding that names the offending ns is actionable; one that says
  ;; "somewhere in this file" is not.
  (let [hits (@#'s/search-source addon-src vec-require-pat)]
    (is (= 1 (count hits)))
    (is (= "hive-mcp.tools.cli" (get-in (first hits) [:bindings :host])))))

(deftest pred-matcher-tests-a-named-predicate
  (is (seq (@#'s/search-source addon-src '[(?pred symbol?) :as ?alias])))
  (testing "an unknown predicate matches NOTHING rather than throwing"
    (is (empty? (@#'s/search-source addon-src '[(?pred no-such-pred?) ?&opts]))))
  (testing "the registry is closed — a pattern off the wire cannot name any var"
    (is (not (contains? s/matcher-preds 'eval)))
    (is (not (contains? s/matcher-preds 'slurp)))))

(deftest a-malli-regex-schema-is-still-matchable
  ;; Why `(?re …)` and not the `[:re "…"]` data spelling the card suggested:
  ;; `[:re "…"]` IS a malli schema, and a vector pattern already matches a
  ;; vector element-wise. The data spelling would have made malli regex
  ;; schemas unmatchable — a real regression traded for a new feature.
  (let [src "(def Email [:re \"^[^@]+@[^@]+$\"])"]
    (is (seq (@#'s/search-source src '[:re ?rx]))
        "the literal malli form must still match as data")))
