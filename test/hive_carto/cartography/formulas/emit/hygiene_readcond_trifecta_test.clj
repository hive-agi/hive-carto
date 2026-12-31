;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.formulas.emit.hygiene-readcond-trifecta-test
  "Trifecta (golden + property + mutation) for hygiene-lint descending reader
   conditionals. Before source-symbols, the lint walked z/sexpr output, in
   which `#?(:clj foo/x)` is an opaque `(read-string \"...\")` call, so an
   undeclared qualifier inside any #? or #?@ branch passed the gate that
   aborts an emit. Pure subject (string -> vector) so all three facets apply
   with zero IO."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [rewrite-clj.zip :as z]
            [hive-carto.cartography.formulas.emit.hygiene :as hygiene]))

;; ---------------------------------------------------------------------------
;; Builders
;; ---------------------------------------------------------------------------

(def ^:private ns-header
  "(ns a.b (:require [clojure.string :as s]))\n\n")

(defn- lint-shape
  "Stable EDN projection: the offending qualifiers, sorted."
  [violations]
  (vec (sort (map :alias violations))))

(def ^:private gen-readcond-args
  "Arg vectors [source] whose ONLY undeclared qualifier sits inside a reader
   conditional, in either splice form, any platform branch, at top level or
   nested."
  (gen/let [qualifier (gen/elements ["nope" "foo.bar" "undeclared"])
            splice?   gen/boolean
            platform  (gen/elements [":clj" ":cljs" ":default"])
            nested?   gen/boolean]
    (let [call (str qualifier "/x")
          rc   (if splice?
                 (str "#?@(" platform " [" call "])")
                 (str "#?(" platform " " call ")"))]
      [(str ns-header
            (if nested?
              (str "(defn f [y] (s/upper-case y) [" rc "])\n")
              (str rc "\n")))])))

(defn- flags-readcond-qualifier?
  "The lint reports a violation for the qualifier hidden in the #? branch."
  [violations]
  (boolean (some #(contains? #{"nope" "foo.bar" "undeclared"} (:alias %))
                 violations)))

(defn- sexpr-walk-lint
  "The pre-fix behaviour, rebuilt without calling the subject: walk the
   z/sexpr forms, so reader conditionals stay opaque strings."
  [source]
  (->> (iterate z/right (z/of-string source))
       (take-while some?)
       (map z/sexpr)
       (mapcat #(tree-seq coll? seq %))
       (filter symbol?)
       (keep (fn [sym]
               (when-let [q (namespace sym)]
                 (when-not (contains? #{"s" "clojure.string" "clojure.core" "a.b"} q)
                   {:sym sym :alias q}))))
       distinct
       vec))

;; ---------------------------------------------------------------------------
;; Trifecta
;; ---------------------------------------------------------------------------

(deftrifecta hygiene-lint-readcond
  hive-carto.cartography.formulas.emit.hygiene/hygiene-lint
  {:apply?        true
   :golden-path   "test/golden/formulas/hygiene-lint-readcond.edn"
   :cases
   {:clean-readcond      [(str ns-header "#?(:clj (s/upper-case \"a\") :cljs (s/lower-case \"a\"))\n")]
    :clj-branch          [(str ns-header "#?(:clj (nope/x 1))\n")]
    :cljs-branch         [(str ns-header "#?(:clj (s/trim \"a\") :cljs (foo.bar/y 2))\n")]
    :splice-nested       [(str ns-header "(defn f [] [#?@(:clj [undeclared/z])])\n")]
    :class-like-allowed  [(str ns-header "#?(:clj (java.util.UUID/randomUUID))\n")]
    :discarded-ignored   [(str ns-header "#_(nope/x 1)\n(defn g [] 1)\n")]}
   :xf            lint-shape
   :gen           gen-readcond-args
   :pred          flags-readcond-qualifier?
   :property-type :pred-fn
   :num-tests     100
   :mutations
   [["sexpr-walk"   sexpr-walk-lint]
    ["always-clean" (fn [_] [])]]})

;; ---------------------------------------------------------------------------
;; Unit pins
;; ---------------------------------------------------------------------------

(deftest source-symbols-descends-reader-conditionals
  (testing "both branches of #? and #?@ are visited, #_ is not"
    (let [syms (set (hygiene/source-symbols
                     "#?(:clj a/x :cljs b/y) #?@(:clj [c/z]) #_(d/w)"))]
      (is (contains? syms 'a/x))
      (is (contains? syms 'b/y))
      (is (contains? syms 'c/z))
      (is (not (contains? syms 'd/w)) "a discarded form is not code"))))

(deftest hygiene-lint-readcond-keeps-clean-sources-clean
  (is (empty? (hygiene/hygiene-lint
               (str ns-header "#?(:clj (s/trim \"a\") :cljs (s/trim \"b\"))\n")))
      "a declared alias inside a reader conditional is not a violation"))

(deftest hygiene-lint-honours-requires-inside-ns-reader-conditionals
  (testing "an alias required inside #? or #?@ of the ns form is declared"
    (is (empty? (hygiene/hygiene-lint
                 (str "(ns a.b (:require [clojure.string :as s]"
                      " #?(:clj [clojure.java.io :as io])))\n"
                      "#?(:clj (io/file \"x\"))\n"))))
    (is (empty? (hygiene/hygiene-lint
                 (str "(ns a.b (:require #?@(:cljs [[goog.string :as gs]])))\n"
                      "(defn f [] #?(:cljs (gs/trim \"x\")))\n")))))
  (testing "an undeclared qualifier is still flagged next to a platform require"
    (is (= ["nope"]
           (mapv :alias (hygiene/hygiene-lint
                         (str "(ns a.b (:require #?(:clj [clojure.java.io :as io])))\n"
                              "#?(:clj (io/file (nope/x)))\n")))))))
