;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.ctx-schema-trifecta-test
  "Trifecta contract for the Action-Algebra ctx boundary validation
.

   Subject: `ctx-schema/validate-ctx` — a malformed ctx must FAIL LOUD
   (:ctx/invalid), an absent fact is legal, extra keys (open map) pass.

   Facets:
   - golden:   stable {:valid? :error} verdict across representative ctx shapes
   - property: subject is total (never throws) and always returns the
               {:valid? bool :error (nil | :ctx/invalid)} verdict shape
   - mutation: an always-valid and an always-invalid validator are both caught"
  (:require [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.action-algebra.ctx-schema :as ctxs]))

;; =============================================================================
;; Contract subject — stable, golden-able verdict (not the humanized errors)
;; =============================================================================

(defn run-ctx-validation
  "Validate `ctx` and project to a stable verdict: {:valid? bool :error kw?}.
   The humanized error text is intentionally dropped — only the type matters
   for the contract (fail-loud with :ctx/invalid)."
  [ctx]
  (let [res (ctxs/validate-ctx ctx)]
    {:valid? (r/ok? res)
     :error  (when (r/err? res) (:error res))}))

;; =============================================================================
;; Cases — valid / absent / malformed / open-map shapes
;; =============================================================================

(def ^:private cases
  {:empty          {}
   :full-valid     {:pure-core-tier 0
                    :tier {"a/b" 0 "a/boundary" 5}
                    :effect-set {"a/b" #{:state :io}}
                    :callers {"a/b" #{"c/d"}}
                    :proposed {"a/b" "(defn b [])"}
                    :file-of {"a/b" "a.clj"}
                    :ctx/resolved #{:tier} :ctx/missing #{:source}}
   :open-extras    {:action :some-action :verb :action/make-pure :tier {"a/b" 0}}
   :bad-tier       {:tier {"a/b" "NOT-AN-INT"}}
   :bad-effects    {:effect-set ["not" "a" "map"]}
   :bad-proposed   {:proposed {"a/b" 42}}
   :bad-pure-tier  {:pure-core-tier "high"}
   :bad-callers    {:callers {"a/b" "not-a-set"}}})

;; =============================================================================
;; Generator — random valid + malformed ctxs prove totality
;; =============================================================================

(def ^:private gen-ctx
  (gen/one-of
   [(gen/return {})
    (gen/fmap (fn [n] {:pure-core-tier n}) gen/small-integer)
    (gen/fmap (fn [s] {:proposed {"a/b" s}}) gen/string-alphanumeric)
    (gen/return {:tier {"a/b" 0}})
    (gen/return {:effect-set {"a/b" #{:state}}})
    (gen/return {:tier {"a/b" "bad"}})
    (gen/return {:proposed {"a/b" 42}})
    (gen/return {:callers {"a/b" "not-a-set"}})
    (gen/return {:action :x :verb :y})]))

(defn- verdict-shape-ok?
  "Property predicate (receives OUTPUT): a {:valid? bool :error kw?} verdict."
  [out]
  (and (map? out)
       (boolean? (:valid? out))
       (contains? #{nil :ctx/invalid} (:error out))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta ctx-validation-contract
  hive-carto.artisan.action-algebra.ctx-schema-trifecta-test/run-ctx-validation
  {:golden-path   "test/golden/action-algebra/ctx-validation.edn"
   :cases         cases
   :gen           gen-ctx
   :pred          verdict-shape-ok?
   :property-type :pred
   :num-tests     100
   :mutations
   [["always-valid"   (fn [_ctx] {:valid? true  :error nil})]
    ["always-invalid" (fn [_ctx] {:valid? false :error :ctx/invalid})]]})
