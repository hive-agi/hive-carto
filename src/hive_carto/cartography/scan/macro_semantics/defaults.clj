;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.scan.macro-semantics.defaults
  "L0 data: macro grammars hive states outright, and the core def heads a
   clj-kondo `:lint-as` target resolves to.

   Everything here is DATA a source reads, never a branch: a project overrides
   an entry through its own descriptor, and unlisted macros are inferred."
  (:require [malli.core :as m]
            [hive-carto.cartography.scan.macro-semantics.schema :as schema]))

(def declared-grammars
  "Macro heads whose grammar hive declares, keyed by canonical head symbol.

   `:reference` heads name a var they do not define (a function schema, a spec)
   and therefore never claim that var's own address."
  {'malli.core/=>              {:type :=>       :name-index 1 :name-style :symbol :address-style :reference}
   'clojure.spec.alpha/fdef    {:type :fdef     :name-index 1 :name-style :symbol :address-style :reference}
   'cljs.spec.alpha/fdef       {:type :fdef     :name-index 1 :name-style :symbol :address-style :reference}
   'malli.experimental/defn    {:type :defn     :name-index 1 :name-style :symbol :address-style :qualified}
   'schema.core/defn           {:type :defn     :name-index 1 :name-style :symbol :address-style :qualified}
   'mount.core/defstate        {:type :defstate :name-index 1 :name-style :symbol :address-style :qualified}
   'clojure.test.check.clojure-test/defspec
   {:type :defspec :name-index 1 :name-style :symbol :address-style :qualified}})

(def core-head-grammars
  "Grammar of each core def head a `:lint-as` mapping may point at, keyed by the
   target's SHORT name so `schema.core/defn` and `clojure.core/defn` agree."
  {"def"         {:name-index 1 :name-style :symbol :address-style :qualified}
   "defonce"     {:name-index 1 :name-style :symbol :address-style :qualified}
   "defn"        {:name-index 1 :name-style :symbol :address-style :qualified}
   "defn-"       {:name-index 1 :name-style :symbol :address-style :qualified}
   "defmacro"    {:name-index 1 :name-style :symbol :address-style :qualified}
   "defprotocol" {:name-index 1 :name-style :symbol :address-style :qualified}
   "defrecord"   {:name-index 1 :name-style :symbol :address-style :qualified}
   "deftype"     {:name-index 1 :name-style :symbol :address-style :qualified}
   "defmulti"    {:name-index 1 :name-style :symbol :address-style :qualified}
   "deftest"     {:name-index 1 :name-style :symbol :address-style :qualified}})

(def naming-parameter-pattern
  "Parameter names that mark a macro's first argument as the form's NAME."
  #"(?i)^(name|sym|symbol|var|subject)$|-(name|sym|symbol|var)$")

(defn declared-grammar?
  "True when x conforms to MacroGrammar."
  [x]
  (m/validate schema/MacroGrammar x))

(m/=> declared-grammar? [:=> [:cat :any] :boolean])
