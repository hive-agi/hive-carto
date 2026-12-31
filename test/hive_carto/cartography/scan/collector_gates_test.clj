;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.collector-gates-test
  "The text gates in alias-edge/source->def-aliases and
   attached-schema/all-schemas skip work. They must never change an answer.
   Each test compares the gated function with the plain computation the gate
   replaced, over sources on both sides of each gate."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.attached-schema :as as]
            [hive-carto.cartography.ns-context :as ns-context]
            [hive-carto.cartography.scan.alias-edge :as alias-edge]
            [hive-carto.cartography.source-forms :as source-forms]
            [hive-shape.parse.schema :as pschema]))

(defn- ungated-def-aliases
  "source->def-aliases as it was before the gates: always read the forms and
   always build the ns context."
  [source fallback-ns features]
  (let [forms   (source-forms/read-forms source features)
        ctx     (ns-context/ns-context source)
        context (cond-> ctx (nil? (:ns-name ctx)) (assoc :ns-name (str fallback-ns)))
        init    #'alias-edge/def-alias-init
        target  #'alias-edge/target-qn]
    (into []
          (keep (fn [form]
                  (when-let [[alias-name t] (init form)]
                    (when-let [to-qn (target context t)]
                      (let [{:keys [line column]} (meta form)]
                        (cond-> {:from-qn (str (:ns-name context) "/" (name alias-name))
                                 :to-qn   to-qn}
                          (integer? line)   (assoc :line line)
                          (integer? column) (assoc :col column)))))))
          forms)))

(def alias-sources
  ["(ns a.b (:require [x.y :as xy] [r.s :refer [f]]))\n(def g xy/run)\n(def h f)\n(def doc \"d\" x.y/z)"
   "(ns a.b (:require [x.y :as xy]))\n(  def\tspaced xy/run)\n(def,comma xy/run)"
   "(ns a.b (:require [x.y :as xy]))\n(defn f [] (xy/run))\n(defmacro m [] 1)\n(defonce o 1)"
   "(ns a.b)\n(def local local-target)\n(def n 42)"
   "(def no-ns other.ns/thing)"
   "#?(:clj (def c x.y/clj-only) :cljs (def c x.y/cljs-only))"
   ""
   "(ns broken (:require [x.y :as xy]))\n(def ok xy/z)\n(def bad"])

(deftest def-alias-gate-is-answer-preserving
  (doseq [src alias-sources features [#{:clj} #{:cljs}]]
    (testing (pr-str src features)
      (is (= (ungated-def-aliases src "fb.ns" features)
             (alias-edge/source->def-aliases src "fb.ns" features))))))

(deftest def-alias-gate-still-finds-whitespace-spellings
  (is (= #{"a.b/spaced" "a.b/comma"}
         (set (map :from-qn (alias-edge/source->def-aliases (nth alias-sources 1) "fb"))))))

(def schema-sources
  ["(ns a.b (:require [malli.core :as m] [x.y :as xy]))\n(defn f [x] x)\n(m/=> f [:=> [:cat :int] :int])\n(m/=> xy/g [:=> [:cat] :nil])"
   "(ns a.b (:require [clojure.spec.alpha :as s]))\n(s/fdef f :args any?)"
   "(ns a.b)\n(defn f [] 1)"
   "(ns a.b)\n(defn f [] {:k \"=>\"})"
   "(m/=> orphan [:=> [:cat] :nil])"
   ""])

(deftest all-schemas-gate-is-answer-preserving
  (doseq [src schema-sources]
    (testing (pr-str src)
      (is (= (pschema/linked-satellites src) (as/all-schemas src))))))

(deftest all-schemas-gate-handles-nil
  (is (= [] (as/all-schemas nil))))
