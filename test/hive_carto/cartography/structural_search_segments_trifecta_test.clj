;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.structural-search-segments-trifecta-test
  "Trifecta contract for SEGMENT wildcards in the structural matcher
   (kanban [CARTO-QUERY] 20260615030251-150e076d).

   Subject: `structural-search/match-pattern` — the pure shape matcher every
   structural query, recipe scan and rewrite rides on.

   A segment (`?&name`, or `_&` without capture) matches zero or more
   CONSECUTIVE children and may sit anywhere in a list/vector pattern. Before
   this contract the matcher was positional with a tail-only rest-capture, so
   `(try ?&body (catch Exception ?e nil))` — the canonical silent-catch shape —
   could not be expressed at all: any body length but the one hard-coded in the
   pattern returned a confident zero.

   Facets:
   - golden:   stable bindings for anchored-tail, mid-pattern, blank, empty and
               nested segments, plus the positional cases that must NOT change
   - property: over generated forms the segment laws hold — widening a
               positional pattern never loses a match, a zero-width segment is
               an identity, `_&` and `?&x` agree on match/no-match, and a
               segment-free pattern still matches iff the arities are equal
   - mutation: the pre-fix TAIL-ONLY matcher and the naive
               segment-is-one-form reading are both caught

   Both mutants compose the real subject through the pattern they hand it — a
   mutant that reimplements the matcher would test the reimplementation."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.structural-search :as ss]
            [hive-test.trifecta :refer [deftrifecta]]
            [rewrite-clj.zip :as z]))

;; =============================================================================
;; Subject
;; =============================================================================

(defn match-bindings
  "Match `:pattern` against the first form of `:src`, returning the bindings as
   a sorted map (EDN-stable) or nil when the shapes do not match.

   Separate from `run-case` so a mutant can reach the REAL matcher without
   re-entering the var the mutation harness has rebound — a mutant that called
   `run-case` would recurse until the stack blew, and the harness would score
   that error as `mutant caught`."
  [{:keys [src pattern]}]
  (some-> (ss/match-pattern pattern (z/of-string src))
          :bindings
          (->> (into (sorted-map)))))

(defn run-case
  "The subject under contract: the mutation harness rebinds THIS var."
  [case-map]
  (match-bindings case-map))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private silent-catch "(try (a) (b) (c) (catch Exception e nil))")
(def ^:private catch-finally "(try (a) (catch Exception e nil) (finally (close!)))")
(def ^:private two-catches   "(try (a) (catch Foo e nil) (catch Bar e nil))")

(def ^:private cases
  "Each case is one {:src :pattern}. The `positional-*` entries are the
   pre-segment behaviour and exist to pin that it did not shift."
  {;; --- segments -------------------------------------------------------
   :anchored-tail      {:src silent-catch
                        :pattern '(try ?&body (catch Exception ?e nil))}
   :blank-segment      {:src silent-catch
                        :pattern '(try _& (catch Exception ?e nil))}
   :mid-segment        {:src catch-finally
                        :pattern '(try ?&body (catch Exception ?e nil) ?&after)}
   :empty-segment      {:src "(try (a) (catch Exception e nil))"
                        :pattern '(try ?&body (catch Exception ?e nil))}
   :segment-absorbs-all {:src silent-catch
                         :pattern '(try ?&everything)}
   :lazy-first-catch   {:src two-catches
                        :pattern '(try ?&body (catch ?klass ?e nil) ?&after)}
   :segment-only-head  {:src "(defn f [x] (inc x) (dec x))"
                        :pattern '(defn ?name ?&rest)}
   :vector-segment     {:src "[1 2 3 4]"
                        :pattern '[1 ?&tail]}
   :nested-segment     {:src "(defn f [x] (swap! st assoc :a 1 :b 2))"
                        :pattern '(defn ?name ?args (swap! ?a ?f ?&kvs))}
   ;; --- positional (unchanged) -----------------------------------------
   :positional-exact   {:src "(try (a) (catch Exception e nil))"
                        :pattern '(try ?body (catch Exception ?e nil))}
   :positional-arity-miss {:src silent-catch
                           :pattern '(try ?body (catch Exception ?e nil))}
   :positional-blank   {:src "(f 1 2)"
                        :pattern '(f _ _)}
   :scalar-literal     {:src "(f 1 2)"
                        :pattern '(f 1 ?second)}
   ;; --- negatives ------------------------------------------------------
   :segment-wrong-anchor {:src silent-catch
                          :pattern '(try ?&body (catch Exception ?e (log! ?e)))}
   :segment-wrong-head   {:src silent-catch
                          :pattern '(when ?&body (catch Exception ?e nil))}})

;; =============================================================================
;; Property — generated forms and the segment laws over them
;; =============================================================================

(def ^:private gen-atom
  (gen/elements ['a 'b 'c 1 2 :k "s" nil true]))

(def ^:private gen-call
  "A small call form plus the source text the matcher will see."
  (gen/let [head (gen/elements ['f 'g 'do 'try 'swap!])
            args (gen/vector gen-atom 0 5)]
    (let [form (cons head args)]
      {:head head :args (vec args) :src (pr-str form)})))

(defn- positional-pattern
  "The exact-arity pattern for a generated call: (head ?a0 ?a1 ...)."
  [{:keys [head args]}]
  (cons head (map #(symbol (str "?a" %)) (range (count args)))))

(defn- matches? [src pattern]
  (some? (ss/match-pattern pattern (z/of-string src))))

(defspec widening-never-loses-a-match 200
  ;; Replacing the positional tail with a segment can only ADD matches. This is
  ;; the law the zero-match diagnostic now advertises, so it must actually hold.
  (prop/for-all [call gen-call]
    (let [{:keys [src head]} call
          positional (positional-pattern call)]
      (if (matches? src positional)
        (matches? src (list head '?&rest))
        true))))

(defspec zero-width-segment-is-an-identity 200
  ;; Appending a segment to a pattern that already matched exactly must not
  ;; break it — the segment absorbs nothing.
  (prop/for-all [call gen-call]
    (let [{:keys [src]} call
          positional (positional-pattern call)]
      (= (matches? src positional)
         (matches? src (concat positional ['_&]))))))

(defspec blank-and-capturing-segments-agree 200
  ;; `_&` and `?&x` differ only in whether the span is bound; they must never
  ;; disagree about WHETHER the form matches.
  (prop/for-all [call gen-call]
    (let [{:keys [src head]} call]
      (= (matches? src (list head '_&))
         (matches? src (list head '?&span))))))

(defspec segment-free-patterns-stay-positional 200
  ;; The fast path must keep its old meaning: match iff the container lengths
  ;; agree, element by element.
  (prop/for-all [call gen-call
                 k    (gen/choose 0 6)]
    (let [{:keys [src head args]} call
          blanks (repeat k '_)]
      (= (= k (count args))
         (matches? src (cons head blanks))))))

(defspec matcher-is-total-on-generated-input 200
  ;; No pattern/source pair may throw — the walker runs over whole repositories.
  (prop/for-all [call gen-call]
    (let [{:keys [src head]} call]
      (every? #(do (matches? src %) true)
              [(list head '?&r)
               (list head '_& '?x)
               (list head '?x '_&)
               (list '?&only)
               (list head)]))))

;; =============================================================================
;; Semantics a schema cannot state — laziness, anchoring, capture text
;; =============================================================================

(deftest segment-binds-the-span-as-source-text
  (testing "a capturing segment joins the span it consumed"
    (is (= {:body "(a) (b) (c)" :e "e"}
           (into {} (run-case (:anchored-tail cases))))))

  (testing "a blank segment consumes the same span without binding it"
    (is (= {:e "e"} (into {} (run-case (:blank-segment cases)))))))

(deftest segments-match-lazily
  (testing "an anchored tail binds up to the FIRST clause that matches"
    (let [{:keys [body after]} (run-case (:lazy-first-catch cases))]
      (is (= "(a)" body))
      (is (= "(catch Bar e nil)" after)))))

(deftest positional-behaviour-is-unchanged
  (testing "a segment-free pattern still requires an exact arity"
    (is (some? (run-case (:positional-exact cases))))
    (is (nil? (run-case (:positional-arity-miss cases))))))

(deftest explain-pattern-teaches-the-segment
  (testing "a positional pattern is told which wildcard would widen it"
    (let [hint (ss/explain-pattern '(try ?body (catch Exception ?e nil)))]
      (is (re-find #"\?&rest" hint))
      (is (re-find #"_&" hint))))

  (testing "a pattern that already carries a segment is not called fixed-length"
    (let [hint (ss/explain-pattern '(try ?&body (catch Exception ?e nil)))]
      (is (re-find #"at least" hint))
      (is (re-find #"lazily" hint))
      (is (not (re-find #"exactly" hint)))))

  (testing "a bare segment explains itself"
    (is (re-find #"zero or more" (ss/explain-pattern '?&body)))
    (is (re-find #"zero or more" (ss/explain-pattern '_&)))))

;; =============================================================================
;; Mutants — both transform the PATTERN and delegate to the real matcher
;; =============================================================================

(defn- segment-sym? [x]
  (and (symbol? x)
       (or (= '_& x)
           (and (> (count (name x)) 2) (= "?&" (subs (name x) 0 2))))))

(defn- tail-only-matcher
  "The pre-fix matcher: a segment is honoured only as the LAST element."
  [{:keys [pattern] :as case-map}]
  (if (and (seq? pattern)
           (some segment-sym? (butlast pattern)))
    nil
    (match-bindings case-map)))

(defn- segment-as-single-form
  "The naive reading: a segment matches exactly one form."
  [{:keys [pattern] :as case-map}]
  (match-bindings (assoc case-map :pattern
                         (if (seq? pattern)
                           (map #(if (segment-sym? %) '_ %) pattern)
                           pattern))))

;; =============================================================================
;; Contract
;; =============================================================================

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta structural-search-segments-contract
  hive-carto.cartography.structural-search-segments-trifecta-test/run-case
  {:golden-path "test/golden/cartography/structural-search/segments.edn"
   :cases       cases
   :mutations   [["tail-only-segments" tail-only-matcher]
                 ["segment-as-single-form" segment-as-single-form]]})
