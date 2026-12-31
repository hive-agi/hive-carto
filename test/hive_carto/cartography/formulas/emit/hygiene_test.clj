;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.emit.hygiene-test
  "Pins hygiene/declared-requires against every libspec shape clojure.core
   accepts in an (ns ...) form, and pins hygiene-lint to stay silent on
   source whose qualifiers those shapes justify.

   A qualifier declared_requires cannot see becomes a :formula/hygiene
   violation, which aborts the whole emit — so an under-reading parser is
   a false refusal of correct generated code, not a cosmetic miss."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.formulas.emit.hygiene :as hygiene]))

(defn- decl
  "declared-requires of a single ns-form source string."
  [src]
  (hygiene/declared-requires (hygiene/top-level-forms src)))

;; ---------------------------------------------------------------------------
;; Prefix lists — clojure.core's libspec? rule says a vector is a LIBSPEC only
;; when its 2nd element is nil or a keyword; anything else sequential is a
;; PREFIX LIST. Both shapes below are accepted by the real reader/loader.
;; ---------------------------------------------------------------------------

(deftest declared-requires-expands-vector-prefix-list
  (let [{:keys [nses aliases]}
        (decl "(ns a.b (:require [clojure [string :as s] [set :as set]]))")]
    (is (contains? nses "clojure.string")
        "vector prefix list must expand to the full ns")
    (is (contains? nses "clojure.set"))
    (is (contains? aliases "s") "alias inside a prefix list is a declared alias")
    (is (contains? aliases "set"))
    (is (not (contains? nses "clojure"))
        "the bare prefix is not itself a required ns")))

(deftest declared-requires-expands-list-prefix-list
  (let [{:keys [nses aliases]}
        (decl "(ns a.b (:require (clojure.java [io :as io] shell)))")]
    (is (contains? nses "clojure.java.io"))
    (is (contains? nses "clojure.java.shell")
        "a bare symbol inside a prefix list expands too")
    (is (contains? aliases "io"))))

(deftest declared-requires-expands-nested-prefix-list
  (let [{:keys [nses aliases]}
        (decl "(ns a.b (:require [clojure [java [io :as io]]]))")]
    (is (contains? nses "clojure.java.io"))
    (is (contains? aliases "io"))))

;; ---------------------------------------------------------------------------
;; :use is a require clause too — its libspecs justify qualifiers just as
;; much as :require's do.
;; ---------------------------------------------------------------------------

(deftest declared-requires-merges-use-clause
  (let [{:keys [nses refers]}
        (decl "(ns a.b (:use [clojure.pprint :only [pprint]] clojure.walk))")]
    (is (contains? nses "clojure.pprint") ":use libspec is a declared ns")
    (is (contains? nses "clojure.walk") ":use bare symbol is a declared ns")
    (is (contains? refers "pprint") ":only is :use's :refer")))

;; ---------------------------------------------------------------------------
;; :as-alias declares an alias without loading — the qualifier is legal.
;; ---------------------------------------------------------------------------

(deftest declared-requires-counts-as-alias
  (let [{:keys [nses aliases]} (decl "(ns a.b (:require [foo.bar :as-alias fb]))")]
    (is (contains? nses "foo.bar"))
    (is (contains? aliases "fb"))))

;; ---------------------------------------------------------------------------
;; Shapes that already worked — regression guards, so the prefix-list fix
;; cannot be paid for with a plain-libspec regression.
;; ---------------------------------------------------------------------------

(deftest declared-requires-plain-shapes-unchanged
  (testing "bare symbol, :as, :refer, multiple :require clauses"
    (let [{:keys [nses aliases refers]}
          (decl (str "(ns a.b\n"
                     "  (:require clojure.walk\n"
                     "            [clojure.edn :as edn]\n"
                     "            [clojure.set :refer [union difference]])\n"
                     "  (:require [clojure.string :as str])\n"
                     "  (:import (java.io File)))"))]
      (is (= #{"clojure.walk" "clojure.edn" "clojure.set" "clojure.string"} nses))
      (is (= #{"edn" "str"} aliases))
      (is (= #{"union" "difference"} refers))))
  (testing "keys are always present and set-valued"
    (let [d (decl "(def x 1)")]
      (is (= {:nses #{} :aliases #{} :refers #{}} d)
          "no ns form -> empty declaration, not nil")))
  (testing ":refer :all is not a refer list"
    (is (= #{} (:refers (decl "(ns a.b (:require [clojure.set :refer :all]))"))))))

(deftest declared-requires-delegates-its-vocabulary-to-hive-shape
  (testing "prefix list, :as-alias and :use/:only are decided by
            hive-shape.validate/ns-form-specs (>= 0.2.58)"
    (let [{:keys [nses aliases refers]}
          (decl (str "(ns a.b\n"
                     "  (:require [clojure [string :as-alias s] [set :as set]])\n"
                     "  (:use [clojure.pprint :only [pprint]]))"))]
      (is (= #{"clojure.string" "clojure.set" "clojure.pprint"} nses)
          "vector prefix list expands; the bare prefix is not itself a ns")
      (is (= #{"s" "set"} aliases) ":as-alias inside a prefix list counts")
      (is (= #{"pprint"} refers) ":use's :only is a refer list"))))

;; ---------------------------------------------------------------------------
;; The consequence: hygiene-lint is the gate that aborts an emit.
;; ---------------------------------------------------------------------------

(deftest hygiene-lint-accepts-prefix-list-aliases
  (is (empty? (hygiene/hygiene-lint
               (str "(ns a.b (:require [clojure [string :as s]]))\n\n"
                    "(defn f [x] (s/upper-case x))\n")))
      "an alias declared inside a prefix list must not read as a violation")
  (is (empty? (hygiene/hygiene-lint
               (str "(ns a.b (:require [clojure [string :as s]]))\n\n"
                    "(defn f [x] (clojure.string/upper-case x))\n")))
      "the expanded ns of a prefix list must not read as a violation"))

(deftest hygiene-lint-accepts-use-clause-qualifiers
  (is (empty? (hygiene/hygiene-lint
               (str "(ns a.b (:use [clojure.string :only [upper-case]]))\n\n"
                    "(defn f [x] (clojure.string/upper-case x))\n")))
      ":use declares the ns, so its qualifier is justified"))

(deftest hygiene-lint-still-has-teeth
  (is (seq (hygiene/hygiene-lint "(ns a.b)\n\n(foo.bar/baz 1)\n"))
      "an undeclared qualifier must still be reported")
  (is (seq (hygiene/hygiene-lint
            (str "(ns a.b (:require [clojure [string :as s]]))\n\n"
                 "(defn f [x] (nope/upper-case x))\n")))
      "prefix-list expansion must not whitelist unrelated qualifiers"))
