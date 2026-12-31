;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.carto.kernel.qn-projection-test
  "The local-name projection every edit target is addressed by.

   CONTRACT — `target/qn->name` drops the NAMESPACE and keeps the ::DISPATCH:

     my.app/alpha              -> alpha
     my.app/calc::premium      -> calc::premium
     ext.core/run::cmd/create  -> run::cmd/create
     plain                     -> plain

   Two ways to get this wrong, both silent, both shipped at least once:

     1. `anchor/->short-name` also drops the discriminator, so every sibling
        defmethod of one multifn collapses onto a single name. This is the
        regression that broke patch-target's `calc::premium` assertion.
     2. A last-slash split (`(peek (str/split qn #\"/\"))` or last-index-of)
        returns DISPATCH TEXT whenever the dispatch value is a namespaced
        keyword: `ext.core/run::cmd/create` -> `create`.

   Both mutants are pinned below, so choosing either projection fails loudly.
   The underlying grammar laws live in hive-shape.parse.anchor-projection-test;
   this ns pins that carto's caller picked the right one."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.target :as target]
            [hive-schemas.test :as schemas-test]
            [hive-shape.parse.anchor :as anchor]
            [hive-test.mutation :as mut]))

(def QnInput
  "Argument schema: qns spanning plain, dispatch-qualified, slash-dispatch and
   namespace-free shapes."
  [:cat
   [:enum "my.app/alpha"
    "my.app/calc::premium"
    "ext.core/run::carto"
    "ext.core/run::cmd/create"
    "demo/handle-method::tools/call"
    "a.b/c"
    "plain"]])

(defn- expected-local-name
  "Reference projection, written independently of hive-shape: strip a leading
   `<ns>/` from the base and re-attach the dispatch verbatim.

   Deliberately NOT implemented with the anchor API — a relation that calls the
   same code it verifies proves nothing."
  [qn]
  (let [idx   (str/index-of qn "::")
        base  (if idx (subs qn 0 idx) qn)
        disc  (when idx (subs qn (+ idx 2)))
        slash (str/index-of base "/")
        local (if slash (subs base (inc slash)) base)]
    (str local (when disc (str "::" disc)))))

(schemas-test/deftrifecta-from-schema qn->name-contract
  hive-carto.artisan.carto.kernel.target/qn->name
  {:in       QnInput
   :out      [:string {:min 1}]
   :rel      (fn [[qn] output] (= (expected-local-name qn) output))
   :mutation false
   :num-tests 60})

(mut/deftest-mutations qn->name-mutants-caught
  hive-carto.artisan.carto.kernel.target/qn->name
  [["the ::dispatch is dropped, collapsing every sibling method onto one name"
    (fn [qn] (anchor/->short-name qn))]
   ["the namespace is retained, so the name is not local at all"
    (fn [qn] qn)]
   ["a last-slash split returns dispatch text as the form name"
    (fn [qn] (peek (str/split (str qn) #"/")))]]
  (fn []
    (is (= "calc::premium" (target/qn->name "my.app/calc::premium"))
        "a dispatch-qualified target keeps its discriminator")
    (is (= "run::cmd/create" (target/qn->name "ext.core/run::cmd/create"))
        "a namespaced-keyword dispatch survives intact")
    (is (= "alpha" (target/qn->name "my.app/alpha"))
        "an ordinary qn loses only its namespace")))

(deftest sibling-dispatches-do-not-collapse
  (testing "two extensions of one multifn keep distinct local names"
    (is (not= (target/qn->name "ext.core/run::carto")
              (target/qn->name "ext.core/run::other")))))

(deftest projection-is-total-on-degenerate-input
  (testing "nil and blank do not throw, and a bare name is its own local name"
    (is (nil? (target/qn->name nil)))
    (is (= "" (target/qn->name "")))
    (is (= "plain" (target/qn->name "plain")))))
