;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.semantic-grep-trifecta-test
  "Trifecta contract for the semantic-grep decode+project path
.

   Subject: `semantic-grep/project-facade-result` — the pure tail that turns a
   raw carto-vector facade result (bare seq | {:success? :count :results}
   envelope | opaque scored points) into structural-grep hits, reusing
   granular/normalize-semantic to unwrap the envelope.

   Facets:
   - golden:   stable hits across the representative facade shapes
   - property: subject is total (never throws), always returns a vec, and every
               surviving hit carries a non-nil string qn
   - mutation: the original silent-zero bug (vec instead of normalize) and a
               dropped qn-filter are both caught"
  (:require [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.semantic-grep :as sg]
            [hive-carto.cartography.repository.granular :as gran]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- carto-row
  "A carto vector row as the facade emits it: tags carry qn/ns/form/vis."
  [id qn ns form dist content]
  {:id id :distance dist :content content
   :tags ["carto" (str "qn:" qn) (str "ns:" ns) (str "form:" form) "vis:public"]})

(defn- truly-opaque
  "An opaque object with no getId/getScore — normalize-semantic must degrade it
   (never throw), and the qn-filter must drop it from hits."
  []
  (reify Object (toString [_] "opaque-point")))

;; =============================================================================
;; Cases — EDN-clean facade shapes; subject dispatches on {:params :raw}
;; =============================================================================

(def ^:private cases
  {:envelope
   {:params {}
    :raw {:success? true :count 2
          :results [(carto-row "e1" "a/f" "a" "defn" 0.1 "(defn f [])")
                    (carto-row "e2" "b/g" "b" "def" 0.4 "(def g 1)")]}}
   :bare-seq
   {:params {}
    :raw [(carto-row "e1" "a/f" "a" "defn" 0.2 "(defn f [x]\n  x)")]}
   :form-filter
   {:params {:form-type "defn"}
    :raw [(carto-row "e1" "a/f" "a" "defn" 0.1 "(defn f [])")
          (carto-row "e2" "a/g" "a" "def" 0.2 "(def g 1)")]}
   :limit-cap
   {:params {:limit 1}
    :raw [(carto-row "e1" "a/f" "a" "defn" 0.1 "(defn f [])")
          (carto-row "e2" "a/g" "a" "defn" 0.2 "(defn g [])")]}
   :qname-fallback
   {:params {}
    :raw [{:id "x1" :_qname "n/m" :distance 0.3 :content "z"}]}
   :mixed-qnless
   {:params {}
    :raw [(carto-row "e1" "a/f" "a" "defn" 0.1 "(defn f [])")
          {:id "e2" :content "y" :tags ["carto"]}]}
   :empty-map  {:params {} :raw {}}
   :nil-raw    {:params {} :raw nil}})

;; =============================================================================
;; Generators — random facade shapes prove totality
;; =============================================================================

(def ^:private gen-row
  (gen/one-of
   [(gen/fmap (fn [n] (carto-row (str "id" n) "a/f" "a" "defn" 0.2 "(defn f [])"))
              gen/nat)
    (gen/fmap (fn [q] {:id "x" :_qname q :distance 0.1 :content "z"})
              (gen/elements ["n/m" "p/q"]))
    (gen/return (truly-opaque))]))

(def ^:private gen-raw
  (gen/one-of
   [(gen/vector gen-row 0 6)
    (gen/fmap (fn [rows] {:success? true :count (count rows) :results rows})
              (gen/vector gen-row 0 6))
    (gen/return nil)
    (gen/return {})]))

(def ^:private gen-case
  (gen/fmap (fn [raw] {:params {} :raw raw}) gen-raw))

;; =============================================================================
;; Contract subject + property predicate
;; =============================================================================

(defn run-semgrep-contract
  "Dispatch a case {:params :raw} through the pure decode+project path."
  [{:keys [params raw]}]
  (sg/project-facade-result (or params {}) raw))

(defn- hits-shape-ok?
  "Property predicate (receives OUTPUT). Two legal shapes, never anything else:

   - a vec of hits, each carrying a non-nil string qn (the qn-filter dropped
     the opaque/untagged rows), or
   - a TYPED error `:carto/opaque-backend-rows` — the case where the backend
     returned rows but NOT ONE was readable. That used to collapse to `[]`,
     i.e. a populated backend reporting 'no matches'
. A silent [] there is now a contract
     violation, so the property accepts the error but never silence."
  [out]
  (or (= :carto/opaque-backend-rows (:error out))
      (and (vector? out)
           (every? (fn [h] (and (map? h) (string? (:qn h)))) out))))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta semgrep-project-contract
  hive-carto.cartography.semantic-grep-trifecta-test/run-semgrep-contract
  {:golden-path   "test/golden/cartography/semantic-grep/project-facade.edn"
   :cases         cases
   :gen           gen-case
   :pred          hits-shape-ok?
   :property-type :pred
   :num-tests     100
   :mutations
   [["vec-not-normalize"
     ;; the ORIGINAL silent-zero: (vec envelope) -> [[:k v]...] pairs, never
     ;; normalize. Envelope case collapses to [] -> golden mismatch.
     (fn [{:keys [params raw]}]
       (sg/rows->hits (or params {})
                      (cond (sequential? raw) raw
                            (map? raw)        (vec raw)
                            :else             [])))]
    ["keep-qnless"
     ;; drop the qn-filter -> :mixed-qnless keeps the tagless row -> mismatch.
     (fn [{:keys [params raw]}]
       (->> (gran/normalize-semantic raw)
            (mapv sg/entry->hit)
            (sg/apply-secondary-filters (or params {}))
            vec))]]})
