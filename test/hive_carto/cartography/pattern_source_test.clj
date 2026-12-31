;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.pattern-source-test
  "Structural patterns as source text: parse keeps reader syntax as reader
   forms and refuses what it cannot carry; emit is its inverse."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.pattern-source :as ps]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.structural-search :as search]))

(def ^:private sources
  "Source patterns covering every reader form and container kind."
  ["(map #(str %) ?xs)" "#()" "#(?f % %2 %&)" "'up" "'(h #(i %))" "@state" "#'v"
   "^:private (ns sample.core)" "^:a ^:b ?x" "^{:a 1 :b 2} [?x]" "#\"a\\d+b\""
   "#:a{:b ?x}" "{'up ?u :k [1 2]}" "#{:a :b}" "\"(?reader-fn x)\"" "?x" "_" "nil"
   "(f 1/2 1.5 \\c :k/w \"s\")" "(try ?&body (catch Exception _ nil))" "[]" "()" "{}"
   "(foo #_x #(bar %))" "(g #(h %) ^:k [#(i %)] '(j #(k %)))"])

(deftrifecta source-pattern-reader ps/parse-source-pattern
  {:golden-path "test/golden/hive-carto/reader-pattern.edn"
   :xf          pr-str
   :cases       {:fn             "(map #(str %) ?xs)"
                 :set            "#{:a :b}"
                 :metadata       "^:private (ns sample.core)"
                 :stacked-meta   "^:a ^:b ?x"
                 :quote          "'up"
                 :deref-var      "[@state #'v]"
                 :regex          "#\"a\\d+b\""
                 :namespaced-map "#:a{:b ?x ?k 1}"
                 :quoted-key     "{'up ?u}"
                 :discard        "#_(dec 0) (inc 1)"
                 :comment        "; lead\n(inc 1) ; tail"
                 :data           '(already ?parsed)}
   :gen         (gen/elements sources)
   :pred        #(= % (ps/parse-source-pattern (ps/emit-source-pattern %)))
   :mutations   [["always-nil" (fn [_] nil)]
                 ["identity" identity]
                 ["edn-reader" edn/read-string]]})

(deftrifecta source-pattern-emit ps/emit-source-pattern
  {:golden-path "test/golden/hive-carto/emit-source-pattern.edn"
   :cases       {:fn         '(map (?reader-fn str %) ?xs)
                 :quote      '(g (?reader-quote k) (?reader-deref s) (?reader-var v))
                 :metadata   '(?reader-meta {:a 1, :b 2} (ns x))
                 :regex      '(?reader-regex "a\\d+b")
                 :map        '{:a 1 :b [2 3]}
                 :string     "(?reader-fn x)"
                 :plain      '(swap! ?a (fn [_] ?expr))}
   :gen         (gen/fmap ps/parse-source-pattern (gen/elements sources))
   :pred        #(= % (ps/emit-source-pattern (ps/parse-source-pattern %)))
   :mutations   [["pr-str" pr-str]
                 ["drops-reader-fn" (fn [p] (pr-str (if (and (seq? p) (= '?reader-fn (first p)))
                                                       (rest p)
                                                       p)))]]})

(deftrifecta source-text-emit ps/emit-source-text
  {:golden-path "test/golden/hive-carto/emit-source-text.edn"
   :apply?      true
   :cases       {:multi-line   ["(new ?a\n     ?b)" {}]
                 :let-body     ["(let [x ?v]\n  (f x)\n  (g x))" {}]
                 :reader-fn    ["(map #(str\n        %)\n     ?xs)" {}]
                 :literals     ["(f 0x1F #:a{:b 1} \"a\nb\")" {}]
                 :inner-comment ["(f ?a ; why\n   ?b)" {}]
                 :one-line     ["(swap! ?a (fn [_] ?expr))" {}]}
   :gen         (gen/tuple (gen/elements sources) (gen/return {}))
   :pred        #(= (ps/parse-source-pattern %) (ps/parse-source-pattern (ps/emit-source-pattern (ps/parse-source-pattern %))))
   :mutations   [["flattens" (fn [text _] (ps/emit-source-pattern (ps/parse-source-pattern text)))]
                 ["nil" (fn [& _] nil)]]})

(deftrifecta explain-reader-form search/explain-pattern
  {:golden-path "test/golden/hive-carto/explain-reader-form.edn"
   :cases       {:reader-fn  '(?reader-fn inc %)
                 :quote      '(?reader-quote up)
                 :meta       '(?reader-meta :k [?x])
                 :contains   '(?contains (?reader-fn inc %))
                 :list       '(inc ?x)}
   :gen         (gen/fmap ps/parse-source-pattern (gen/elements sources))
   :pred        string?
   :mutations   [["no-reader-clause" (fn [p] (str "Pattern is a scalar — matches only literal equality with `"
                                                 (pr-str p) "`."))]
                 ["nil" (fn [_] nil)]]})

(deftest emit-substitutes-captures-through-the-callback
  (testing "a capture renders as the text the callback returns, with its #() context"
    (let [seen (atom [])
          text (ps/emit-source-pattern '(f ?a (?reader-fn g ?b %))
                                       {:capture-text (fn [cap in-fn?]
                                                        (swap! seen conj [cap in-fn?])
                                                        (str "<" (name cap) ">"))})]
      (is (= "(f <?a> #(g <?b> %))" text))
      (is (= [['?a false] ['?b true]] @seen))))
  (testing ":reader-fn? marks every capture as inside a surviving #()"
    (let [seen (atom [])]
      (ps/emit-source-pattern '(f ?a) {:reader-fn? true
                                       :capture-text (fn [_cap in-fn?] (swap! seen conj in-fn?) "x")})
      (is (= [true] @seen))))
  (testing "a malformed reader form is refused, not printed"
    (is (= :pattern/malformed-reader-form
           (:reason (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                          (ps/emit-source-pattern '(?reader-quote a b))))))))))

(deftest parse-refuses-what-a-pattern-cannot-carry
  (doseq [[source reason] [["#?(:clj 1 :cljs 2)" :pattern/unsupported-syntax]
                           ["(f #?@(:clj [1]))" :pattern/unsupported-syntax]
                           ["#inst \"2020-01-01\"" :pattern/unsupported-syntax]
                           ["#=(+ 1 2)" :pattern/unsupported-syntax]
                           ["(g ::k ?x)" :pattern/unsupported-syntax]
                           ["#::{:b 1}" :pattern/unsupported-syntax]
                           ["`(a ~b)" :pattern/unsupported-syntax]
                           ["(f ~x)" :pattern/unsupported-syntax]
                           ["{:a 1 :b}" :pattern/unsupported-syntax]
                           ["{:a 1 :a 2}" :pattern/unsupported-syntax]
                           ["#{1 1}" :pattern/unsupported-syntax]
                           ["" :pattern/empty]
                           ["; only a comment" :pattern/empty]
                           ["#_(discarded)" :pattern/empty]
                           ["(a) (b)" :pattern/several-forms]]]
    (let [e (is (thrown? clojure.lang.ExceptionInfo (ps/parse-source-pattern source)) source)]
      (is (= reason (:reason (ex-data e))) source)
      (is (string? (ex-message e)) source))))
