;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.inline-form-test
  "AAMCP-F2b: the carto inline-form recipe engine. Two pure, IO-free targets —
   `parse-inlinable-defn` (the safety gate) and `inline-call-sites` (the
   behaviour-preserving rewrite). The recipe REFUSES anything it cannot prove
   safe rather than emitting a wrong patch; arguments are `let`-bound so each
   evaluates exactly once, in order."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.recipes.inline-form :as c]))

;; ---------------------------------------------------------------------------
;; parse-inlinable-defn — the safety gate
;; ---------------------------------------------------------------------------

(deftest parse-accepts-simple-defn
  (is (= {:short-name "add" :params ["x" "y"] :body-text "(+ x y)"}
         (c/parse-inlinable-defn "(defn add [x y] (+ x y))")))
  (testing "docstring + attr-map are stripped; body text is preserved verbatim"
    (is (= {:short-name "f" :params ["x"] :body-text "(inc x)"}
           (c/parse-inlinable-defn "(defn f \"doc\" {:private true} [x] (inc x))"))))
  (testing "multi-body keeps every form"
    (is (= "(a x) (b x)"
           (:body-text (c/parse-inlinable-defn "(defn f [x] (a x) (b x))")))))
  (testing "zero-arg const"
    (is (= {:short-name "k" :params [] :body-text "42"}
           (c/parse-inlinable-defn "(defn k [] 42)")))))

(deftest parse-refusal-cases
  (is (= :not-a-defn               (:error (c/parse-inlinable-defn "(def x 1)"))))
  (is (= :not-a-defn               (:error (c/parse-inlinable-defn "(defmacro m [x] x)"))))
  (is (= :destructuring-params     (:error (c/parse-inlinable-defn "(defn f [{:keys [a]}] a)"))))
  (is (= :prepost-map              (:error (c/parse-inlinable-defn "(defn f [x] {:pre [(pos? x)]} x)"))))
  (is (= :recursive                (:error (c/parse-inlinable-defn "(defn f [x] (f (dec x)))"))))
  (is (= :recursive                (:error (c/parse-inlinable-defn "(defn f [x] (my.ns/f x))")))
      "self-reference via a qualified name is still recursion")
  (is (= :empty-body               (:error (c/parse-inlinable-defn "(defn f [x])")))))

;; ---------------------------------------------------------------------------
;; inline-call-sites — behaviour-preserving rewrite
;; ---------------------------------------------------------------------------

(deftest inline-let-binds-args-eval-once
  (testing "each argument is let-bound exactly once, in order"
    (let [r (c/inline-call-sites "(defn u [] (add (rand) (g b)))" "add" ["x" "y"] "(+ x y)")]
      (is (= 1 (:rewrote r)))
      (is (= "(defn u [] (let [x (rand) y (g b)] (+ x y)))" (:new-text r))
          "(rand) is bound once, not duplicated into the body")))
  (testing "multiple call sites all rewrite"
    (is (= 2 (:rewrote (c/inline-call-sites "(defn u [] (add 1 2) (add a b))"
                                            "add" ["x" "y"] "(+ x y)")))))
  (testing "zero-arg inlines to (do body)"
    (is (= "(defn u [] (+ 1 (do 42)))"
           (:new-text (c/inline-call-sites "(defn u [] (+ 1 (k)))" "k" [] "42")))))
  (testing "anonymous-fn reader literal in the body survives as text"
    (is (= "(defn u [] (let [x 1] (map #(+ % x) ys)))"
           (:new-text (c/inline-call-sites "(defn u [] (mf 1))" "mf" ["x"] "(map #(+ % x) ys)"))))))

(deftest inline-refuses-unsafe-call-sites
  (testing "arity mismatch refuses (would silently change behaviour)"
    (is (= :arity-mismatch
           (:error (c/inline-call-sites "(defn u [] (add 1))" "add" ["x" "y"] "(+ x y)")))))
  (testing "a non-call (value) reference refuses — can't delete the def safely"
    (is (= :non-call-reference
           (:error (c/inline-call-sites "(defn u [] (map add xs))" "add" ["x" "y"] "(+ x y)"))))
    (is (= :non-call-reference
           (:error (c/inline-call-sites "(defn u [] #'add)" "add" ["x"] "x"))))))

(deftest inline-leaves-unrelated-code-untouched
  (is (= {:new-text "(defn u [] (+ 1 2))" :rewrote 0}
         (c/inline-call-sites "(defn u [] (+ 1 2))" "add" ["x" "y"] "(+ x y)"))
      "no call site -> zero rewrites, text byte-identical"))

;; ---------------------------------------------------------------------------
;; parse-inlinable-defn — multi-arity + variadic (AAMCP-F2b-v2b)
;; ---------------------------------------------------------------------------

(deftest parse-accepts-multi-arity
  (testing "two-arity defn returns :arities (no top-level :params/:body-text)"
    (let [r (c/parse-inlinable-defn "(defn f ([x] x) ([x y] (+ x y)))")]
      (is (= "f" (:short-name r)))
      (is (nil? (:params r))    "single-arity shape suppressed for multi-arity")
      (is (nil? (:body-text r)) "single-arity shape suppressed for multi-arity")
      (is (= [{:params ["x"]     :variadic? false :body-text "x"}
              {:params ["x" "y"] :variadic? false :body-text "(+ x y)"}]
             (:arities r))))))

(deftest parse-accepts-variadic
  (testing "single variadic arity: :arities with :variadic? true + :rest"
    (let [r (c/parse-inlinable-defn "(defn f [x & xs] (cons x xs))")]
      (is (= "f" (:short-name r)))
      (is (= [{:params ["x"] :variadic? true :rest "xs" :body-text "(cons x xs)"}]
             (:arities r)))))
  (testing "multi-arity with one variadic clause"
    (let [r (c/parse-inlinable-defn "(defn f ([x] x) ([x & xs] (cons x xs)))")]
      (is (= 2 (count (:arities r))))
      (is (false? (:variadic? (first  (:arities r)))))
      (is (true?  (:variadic? (second (:arities r)))))
      (is (= "xs" (:rest      (second (:arities r))))))))

;; ---------------------------------------------------------------------------
;; inline-call-sites — multi-arity dispatch + variadic semantics (v2b)
;; ---------------------------------------------------------------------------

(deftest inline-multi-arity-dispatches-by-arg-count
  (testing "2-arity defn called with 2 args picks the 2-arity body"
    (let [arities [{:params ["x"]     :variadic? false :body-text "x"}
                   {:params ["x" "y"] :variadic? false :body-text "(+ x y)"}]
          r       (c/inline-call-sites "(defn u [] (f 1 2))" "f" arities)]
      (is (= 1 (:rewrote r)))
      (is (= "(defn u [] (let [x 1 y 2] (+ x y)))" (:new-text r)))))
  (testing "3-arity in a 3-clause defn dispatches at the 3-arg call"
    (let [arities [{:params ["x"]         :variadic? false :body-text "x"}
                   {:params ["x" "y"]     :variadic? false :body-text "(+ x y)"}
                   {:params ["x" "y" "z"] :variadic? false :body-text "(+ x y z)"}]
          r       (c/inline-call-sites "(defn u [] (f a b c))" "f" arities)]
      (is (= 1 (:rewrote r)))
      (is (= "(defn u [] (let [x a y b z c] (+ x y z)))" (:new-text r))))))

(deftest inline-variadic-preserves-rest-semantics
  (testing "variadic call with only fixed args -> rest binds to nil"
    (let [arities [{:params ["x"] :variadic? true :rest "xs" :body-text "(cons x xs)"}]
          r       (c/inline-call-sites "(defn u [] (f 1))" "f" arities)]
      (is (= 1 (:rewrote r)))
      (is (= "(defn u [] (let [x 1 xs nil] (cons x xs)))" (:new-text r)))))
  (testing "variadic call with rest args -> rest binds to a (list ...)"
    (let [arities [{:params ["x"] :variadic? true :rest "xs" :body-text "(cons x xs)"}]
          r       (c/inline-call-sites "(defn u [] (f 1 2 3))" "f" arities)]
      (is (= 1 (:rewrote r)))
      (is (= "(defn u [] (let [x 1 xs (list 2 3)] (cons x xs)))" (:new-text r))))))

(deftest inline-loud-refusal-on-ambiguous-call
  (testing "multi-arity defn called with arg-count matching no arity refuses LOUD"
    (let [arities [{:params ["x"]     :variadic? false :body-text "x"}
                   {:params ["x" "y"] :variadic? false :body-text "(+ x y)"}]
          r       (c/inline-call-sites "(defn u [] (f 1 2 3))" "f" arities)]
      (is (= :no-matching-arity (:error r))
          "reverse-report is honest about the refusal")
      (is (string? (:reason r))
          "LOUD reason surfaces the available arities for debugging")))
  (testing "single-fixed-arity legacy path keeps :arity-mismatch error kw"
    (is (= :arity-mismatch
           (:error (c/inline-call-sites "(defn u [] (add 1))" "add"
                                        ["x" "y"] "(+ x y)"))))))

;; ---------------------------------------------------------------------------
;; rewrite-body-cross-ns — cross-ns inline support (AAMCP-F2b-v2a)
;; ---------------------------------------------------------------------------
;;
;; The rewriter takes a body-text from `source-ns` and produces a body usable
;; from `target-ns` plus the requires the target file must gain. Same-ns calls
;; are handled directly by the inline-form composite (this pass is not
;; consulted); the tests here exercise the cross-ns decisions only.

(def ^:private rewrite-body
  "Var-deref to reach the private cross-ns rewriter from tests."
  #'c/rewrite-body-cross-ns)

(deftest cross-ns-bare-sym-qualifies-via-derived-alias
  (testing "bare same-ns def becomes `alias/sym` and the require is collected"
    (let [r (rewrite-body
             "(+ (helper x) 1)" #{"x"}
             "a.b" #{"helper"} {:requires []}
             "c.d" #{}          {:requires []})]
      (is (= "(+ (b/helper x) 1)" (:new-body r))
          "alias derived from last segment of source-ns")
      (is (= #{{:ns "a.b" :as "b"}} (:requires r))
          "target file gains a single :require for the source ns"))))

(deftest cross-ns-bare-sym-prefers-target-existing-alias
  (testing "if target ns already aliases source-ns, the rewrite reuses that alias"
    (let [r (rewrite-body
             "(helper x)" #{"x"}
             "a.b" #{"helper"} {:requires []}
             "c.d" #{}          {:requires [{:ns "a.b" :as "ab"}]})]
      (is (= "(ab/helper x)" (:new-body r))
          "existing alias wins over the derived default")
      (is (empty? (:requires r))
          "no new require needed when the alias is already in place"))))

(deftest cross-ns-aliased-sym-resolves-via-source-decl
  (testing "alias unbound in target: inject {:ns src-fq :as src-alias} as a require"
    (let [r (rewrite-body
             "(db/save! x)" #{"x"}
             "a.b" #{} {:requires [{:ns "data.api" :as "db"}]}
             "c.d" #{} {:requires []})]
      (is (= "(db/save! x)" (:new-body r))
          "token stays verbatim; the require makes it resolve")
      (is (= #{{:ns "data.api" :as "db"}} (:requires r)))))
  (testing "target binds same alias to the same fq -> no rewrite, no require"
    (let [r (rewrite-body
             "(db/save! x)" #{"x"}
             "a.b" #{} {:requires [{:ns "data.api" :as "db"}]}
             "c.d" #{} {:requires [{:ns "data.api" :as "db"}]})]
      (is (= "(db/save! x)" (:new-body r)))
      (is (empty? (:requires r))))))

(deftest cross-ns-collision-name-shadowed-by-target-def
  (testing "bare source same-ns ref is shadowed by a target-ns def -> LOUD"
    (let [r (rewrite-body
             "(helper x)" #{"x"}
             "a.b" #{"helper"} {:requires []}
             "c.d" #{"helper"} {:requires []})]
      (is (= :cross-ns/collision (:error r)))
      (let [c (first (get-in r [:detail :collisions]))]
        (is (= :collision-bare-def (:kind c)))
        (is (= "helper" (:name c)))
        (is (= "a.b"    (:source-ns c)))
        (is (= "c.d"    (:target-ns c)))))))

(deftest cross-ns-collision-alias-rebound
  (testing "source alias and target alias share spelling but bind different fqs"
    (let [r (rewrite-body
             "(db/save! x)" #{"x"}
             "a.b" #{} {:requires [{:ns "data.api" :as "db"}]}
             "c.d" #{} {:requires [{:ns "other.db" :as "db"}]})]
      (is (= :cross-ns/collision (:error r)))
      (let [c (first (get-in r [:detail :collisions]))]
        (is (= :collision-alias-rebound (:kind c)))
        (is (= "db"        (:alias c)))
        (is (= "data.api"  (:source-fq c)))
        (is (= "other.db"  (:target-fq c)))))))

(deftest cross-ns-leaves-core-special-and-params-untouched
  (testing "params, clojure.core fns, special forms, and Java classes are not rewritten"
    (let [r (rewrite-body
             "(let [a x] (if (pos? a) (Integer/parseInt s) (throw (ex-info \"no\" {}))))"
             #{"x" "s"}
             "a.b" #{"helper"} {:requires []}
             "c.d" #{}          {:requires []})]
      (is (not (:error r)))
      (is (= "(let [a x] (if (pos? a) (Integer/parseInt s) (throw (ex-info \"no\" {}))))"
             (:new-body r))
          "no token in the body needs cross-ns qualification")
      (is (empty? (:requires r))))))

(deftest cross-ns-mixed-bare-and-aliased
  (testing "one bare same-ns ref AND one aliased ref in the same body"
    (let [r (rewrite-body
             "(+ (helper x) (db/load! x))" #{"x"}
             "a.b" #{"helper"} {:requires [{:ns "data.api" :as "db"}]}
             "c.d" #{}          {:requires []})]
      (is (= "(+ (b/helper x) (db/load! x))" (:new-body r)))
      (is (= #{{:ns "a.b"      :as "b"}
               {:ns "data.api" :as "db"}}
             (:requires r))))))
