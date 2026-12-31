;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.regex-characterization-test
  "Characterization tests pinning current regex-based behavior for functions
   that will migrate to rewrite-clj AST operations. Every test here must
   stay GREEN after the regex→zipper swap — any RED = regression.

   Functions under test:
   1. composites/extract-ns-refs        — ns-qualified ref extraction
   2. composites/rename-in-form-text    — symbol renaming (3 patterns)
   3. composites/collect-used-aliases   — alias/symbol usage detection
   4. composites/collect-used-bare-symbols — bare symbol token scan
   5. queries/extract-docstring         — docstring extraction from def forms"
  (:require [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.composites :as composites]))

;; =============================================================================
;; Private fn refs — retargeted after ARTISAN Phase 3/4 decomposition.
;; =============================================================================

(def ^:private extract-ns-refs          composites/extract-ns-refs)
(def ^:private rename-in-form-text      composites/rename-in-form-text)
(def ^:private collect-used-aliases     @(resolve 'hive-carto.artisan.carto.recipes.prune-requires/collect-used-aliases))
(def ^:private collect-used-bare-symbols @(resolve 'hive-carto.artisan.carto.recipes.prune-requires/collect-used-bare-symbols))
(def ^:private extract-docstring        @(resolve 'hive-carto.artisan.carto.read.definition/extract-docstring))

;; =============================================================================
;; 1. extract-ns-refs
;; =============================================================================

(deftest extract-ns-refs-correct-behavior
  (testing "finds aliased references"
    (is (= #{"db" "log" "str"}
           (extract-ns-refs
             "(defn process [order]
                (db/save! order)
                (log/info \"saved\")
                (str/join \",\" items))"))))

  (testing "excludes clojure.core and clj/cljs"
    (is (not (contains?
               (extract-ns-refs "(clojure.core/println x) (clj/foo y)")
               "clojure.core")))
    (is (not (contains?
               (extract-ns-refs "(clj/foo y)")
               "clj"))))

  (testing "handles fully qualified names"
    (is (= #{"my.deep.ns"}
           (extract-ns-refs "(my.deep.ns/function x)"))))

  (testing "handles empty"
    (is (= #{} (extract-ns-refs "")))))

(deftest extract-ns-refs-hardening
  ;; Previously "known bugs" — fixed via string/keyword stripping + nil guard.
  ;; These assertions pin the NEW (correct) behavior.

  (testing "nil input → #{} (no NPE)"
    (is (= #{} (extract-ns-refs nil))))

  (testing "does not leak keyword namespace — :other/kw must not produce \"ther\""
    (is (= #{} (extract-ns-refs ":other/kw")))
    (is (not (contains? (extract-ns-refs "::my-kw :other/kw") "ther"))))

  (testing "does not leak keyword with slash — :elisp/eval-failed must not produce \"lisp\""
    (is (= #{} (extract-ns-refs ":elisp/eval-failed")))
    (is (not (contains? (extract-ns-refs ":elisp/eval-failed") "lisp"))))

  (testing "does not leak string content — \"fake/ref\" must not produce \"ake\""
    (is (= #{} (extract-ns-refs "\"fake/ref\"")))
    (is (not (contains? (extract-ns-refs "\"fake/ref\"") "ake"))))

  (testing "reader-legal Unicode prefixes stay outside the require shape"
    (is (= #{"db"}
           (extract-ns-refs
            "(do (г/Ms x) (日本語/呼ぶ x) (db/save! x))"))))

  (testing "real refs alongside keywords/strings are still found"
    (is (= #{"db"}
           (extract-ns-refs
             "(db/save! x) :other/kw \"fake/ref\" :elisp/eval-failed")))))

(deftest extract-ns-refs-quote-stripping
  ;; Bug 20260427164344-77bb2e40 — quoted symbols leaked their namespace
  ;; into the ref set, causing extract-namespace to emit spurious requires
  ;; for dynamic resolution targets.

  (testing "single-quoted ns-qualified symbol does not contribute prefix"
    (is (= #{}
           (extract-ns-refs
            "(requiring-resolve 'hive-mcp.crystal.recall/get-buffered-recalls)"))))

  (testing "real ref alongside quoted ref keeps only the real one"
    (is (= #{"db"}
           (extract-ns-refs
            "(db/save! x) (requiring-resolve 'foo.bar/baz)"))))

  (testing "multiple quoted refs all skipped"
    (is (= #{}
           (extract-ns-refs
            "'a.b/c '(d.e/f g.h/i) (find-var 'x.y/z)"))))

  (testing "nested quote inside larger expression — only quoted children pruned"
    (is (= #{"log"}
           (extract-ns-refs
            "(log/info \"calling\" 'foo.bar/dynamic-target)")))))

(deftest extract-ns-requires-java-class-filter
  ;; Bug 20260427164344-77bb2e40 — Java class refs like `java.time.Instant/now`
  ;; produced spurious :require lines because the prefix `java.time.Instant`
  ;; contains `.` and was treated as a fully-qualified Clojure namespace.
  ;; The fix filters prefixes whose last segment starts with an uppercase
  ;; letter.

  (testing "java.time.Instant ref is filtered"
    (let [reqs (composites/extract-ns-requires
                "(java.time.Instant/now)"
                {:requires []})]
      (is (not-any? #(= "java.time.Instant" (:ns %)) reqs))))

  (testing "clojure.lang.PersistentVector class ref is filtered"
    (let [reqs (composites/extract-ns-requires
                "(clojure.lang.PersistentVector/EMPTY)"
                {:requires []})]
      (is (not-any? #(= "clojure.lang.PersistentVector" (:ns %)) reqs))))

  (testing "lowercase fully-qualified ns is still emitted"
    (let [reqs (composites/extract-ns-requires
                "(my.deep.ns/foo)"
                {:requires []})]
      (is (some #(= "my.deep.ns" (:ns %)) reqs))))

  (testing "alias resolved against ns-decl still wins over class heuristic"
    (let [reqs (composites/extract-ns-requires
                "(Logger/info x)"
                {:requires [{:ns "fake.alias.target" :as "Logger"}]})]
      ;; Alias takes precedence — but a single-segment Uppercase prefix
      ;; without alias would be dropped by the existing 'no-dot' rule
      ;; anyway. Document: Logger as alias works (we don't filter aliases).
      (is (some #(= "fake.alias.target" (:ns %)) reqs)))))

;; =============================================================================
;; 2. rename-in-form-text
;; =============================================================================

(deftest rename-in-form-text-bare
  (testing "renames bare symbol occurrence"
    (is (= "(defn caller [x] (renamed x))"
           (rename-in-form-text
             "(defn caller [x] (helper x))"
             "helper" "renamed" "my.ns"))))

  (testing "does not rename partial match (prefix)"
    (is (= "(defn f [x] (my-helper x) (renamed x))"
           (rename-in-form-text
             "(defn f [x] (my-helper x) (helper x))"
             "helper" "renamed" "my.ns"))))

  (testing "does not rename partial match (suffix)"
    (is (= "(defn f [x] (helper-extra x) (renamed x))"
           (rename-in-form-text
             "(defn f [x] (helper-extra x) (helper x))"
             "helper" "renamed" "my.ns")))))

(deftest rename-in-form-text-qualified
  (testing "renames fully qualified reference"
    (is (= "(my.ns/renamed x)"
           (rename-in-form-text
             "(my.ns/helper x)"
             "helper" "renamed" "my.ns"))))

  (testing "renames aliased reference"
    (is (= "(alias/renamed x)"
           (rename-in-form-text
             "(alias/helper x)"
             "helper" "renamed" "my.ns"))))

  (testing "renames all three patterns in one form"
    (let [input  "(defn caller [x]
                    (helper x)
                    (my.ns/helper x)
                    (alias/helper x))"
          result (rename-in-form-text input "helper" "new-helper" "my.ns")]
      (is (not (re-find #"(?<![a-zA-Z0-9_/-])helper(?![a-zA-Z0-9_-])" result))
          "no bare 'helper' remains")
      (is (re-find #"new-helper" result)
          "new-helper appears"))))

(deftest rename-in-form-text-nil-ns
  (testing "nil ns-name skips fully-qualified pass"
    (let [result (rename-in-form-text "(helper x)" "helper" "renamed" nil)]
      (is (= "(renamed x)" result)))))

(deftest rename-in-form-text-special-chars
  (testing "handles symbols with ? ! * in name"
    (is (= "(valid? x)"
           (rename-in-form-text "(check? x)" "check?" "valid?" "my.ns"))))

  (testing "handles symbols with dots in namespace"
    (is (= "(my.deep.ns/renamed x)"
           (rename-in-form-text "(my.deep.ns/old-fn x)" "old-fn" "renamed" "my.deep.ns")))))

(deftest rename-in-form-text-preserves-metadata
  (testing "^:private on a def name survives the rename"
    (is (= "(def ^:private renamed \"body\")"
           (rename-in-form-text
             "(def ^:private old-name \"body\")"
             "old-name" "renamed" "my.ns"))))

  (testing "stacked metadata, including a map reader macro, survives"
    (is (= "(def ^:private ^{:prompt/run-parameter true} renamed \"body\")"
           (rename-in-form-text
             "(def ^:private ^{:prompt/run-parameter true} old-name \"body\")"
             "old-name" "renamed" "my.ns"))))

  (testing "metadata on a defn name survives"
    (is (= "(defn ^:no-doc renamed [x] x)"
           (rename-in-form-text
             "(defn ^:no-doc old-name [x] x)"
             "old-name" "renamed" "my.ns"))))

  (testing "a type hint elsewhere in the form is left alone"
    (is (= "(defn renamed [^String s] s)"
           (rename-in-form-text
             "(defn old-name [^String s] s)"
             "old-name" "renamed" "my.ns")))))

;; =============================================================================
;; 3. collect-used-aliases
;; =============================================================================

(deftest collect-used-aliases-basic
  (testing "finds alias/symbol patterns"
    (is (= #{"db" "str"}
           (collect-used-aliases
             "(db/save! x) (str/join y)"))))

  (testing "excludes keyword namespaces"
    (is (not (contains?
               (collect-used-aliases "::kw/thing :other/kw")
               "kw"))))

  (testing "handles empty input"
    (is (= #{} (collect-used-aliases ""))))

  (testing "ignores bare symbols (no slash)"
    (is (= #{} (collect-used-aliases "(foo x) (bar y)")))))

;; =============================================================================
;; 4. collect-used-bare-symbols
;; =============================================================================

(deftest collect-used-bare-symbols-basic
  (testing "finds all bare tokens"
    (let [result (collect-used-bare-symbols
                   "(defn foo [x y] (bar x) (baz? y))")]
      (is (contains? result "foo"))
      (is (contains? result "bar"))
      (is (contains? result "baz?"))
      (is (contains? result "x"))
      (is (contains? result "defn"))))

  (testing "excludes tokens after / (alias prefix captured, not callee)"
    (let [result (collect-used-bare-symbols "db/save!")]
      ;; db is captured as bare symbol (before /), save! is not
      (is (contains? result "db"))
      (is (not (contains? result "save!")))))

  (testing "excludes keyword symbols"
    (let [result (collect-used-bare-symbols ":keyword ::namespaced")]
      (is (not (contains? result "keyword")))
      (is (not (contains? result "namespaced")))))

  (testing "handles empty"
    (is (= #{} (collect-used-bare-symbols "")))))

;; =============================================================================
;; 5. extract-docstring
;; =============================================================================

(deftest extract-docstring-basic
  (testing "extracts defn docstring"
    (is (= "my docstring"
           (extract-docstring "(defn foo \"my docstring\" [x] x)"))))

  (testing "extracts defn- docstring"
    (is (= "private fn"
           (extract-docstring "(defn- priv \"private fn\" [x] x)"))))

  (testing "extracts def docstring"
    (is (= "a constant"
           (extract-docstring "(def bar \"a constant\" 42)"))))

  (testing "returns nil when no docstring"
    (is (nil? (extract-docstring "(defn foo [x] x)"))))

  (testing "handles nil input"
    (is (nil? (extract-docstring nil))))

  (testing "handles empty string"
    (is (nil? (extract-docstring ""))))

  (testing "handles multiline docstring"
    (is (= "line1\n  line2"
           (extract-docstring "(defn foo \"line1\n  line2\" [x] x)")))))

(deftest extract-docstring-edge-cases
  (testing "does not match string inside body as docstring"
    ;; (defn foo [x] "not a docstring") — argvec before string
    (is (nil? (extract-docstring "(defn foo [x] \"not a docstring\")"))))

  (testing "handles defmacro"
    (is (= "macro doc"
           (extract-docstring "(defmacro m \"macro doc\" [& body] body)")))))
