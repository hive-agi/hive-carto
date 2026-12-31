;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.contract-registry-trifecta-test
  "Schema-derived facets for `contract-registry`, driven by its `m/=>`
   contracts. Only the pure fns are exercised: the registering ones touch the
   live malli function-schema registry."
  (:require [hive-schemas.test :as hst]
            [hive-carto.artisan.action-algebra.contract-registry :as creg]
            [hive-carto.test-support.contract-io :as cio]))

;; `forget`'s contract takes a three-level registry map of :any leaves; at
;; full size its generator exhausts a 2g heap, and a :map-of over a two-key
;; enum stalls hunting for distinct keys. The facet keeps the SAME shape but
;; draws from fixed registries that hold the forgotten entry, a sibling, and
;; an unrelated key.
(def ^:private registries
  [{}
   {:a {'x.y {'f 1}}}
   {:a {'x.y {'f 1 'g 2}} :b {'x.z {'f 3}}}
   {:a {'x.z {'g 4}}}])

(def ^:private ForgetIn
  [:cat
   [:map-of {:gen/elements registries} :keyword [:map-of :symbol [:map-of :symbol :any]]]
   [:enum :a :b] [:enum 'x.y 'x.z] [:enum 'f 'g]])

;; THEOREM: forget removes exactly the one [ns name] entry under the key and
;; leaves every other entry untouched.
(hst/deftrifecta-from-schema forget-drops-one-entry
  creg/forget
  {:in  ForgetIn
   :out (cio/out #'creg/forget)
   :rel (fn [[reg k ns-sym nm] out]
          (and (not (contains? (get-in out [k ns-sym] {}) nm))
               (= (dissoc (get-in reg [k ns-sym] {}) nm) (get-in out [k ns-sym] {}))
               (= (dissoc reg k) (dissoc out k))))
   :num-tests 100
   :n-cases 4})

;; THEOREM: subject-of answers an [ns name] pair of symbols or nil.
(hst/deftrifecta-from-schema subject-of-is-a-symbol-pair
  creg/subject-of
  {:in  (cio/in #'creg/subject-of)
   :out (cio/out #'creg/subject-of)
   :rel (fn [_ out] (or (nil? out) (every? symbol? out)))
   :num-tests 100})
