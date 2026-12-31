;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.structural-grep-kwforms-trifecta-test
  "Trifecta contract for structural-grep's classify+name path
.

   Subject: `structural-grep/search-source` — the pure walker that decides
   WHICH top-level forms are named definitions and what they are called.

   The invariant under test is CONFORMALITY, not just correctness: every hit
   structural-grep reports must also be addressable in the projection the
   carto INDEXER stores for the same source. That projection is not
   re-derived here — `pforms/addressable-handles` IS the definition, shared
   with the indexer, so this contract cannot drift away from the thing it
   claims to check. The bug it pins had grep and index disagreeing about one
   file: grep returned 0 reg-subs for a namespace search had indexed 30 of.

   Mutants likewise compose the REAL walker, rebinding the published
   `*classifier*` seam (DIP) rather than reimplementing the walk — a mutant
   that reimplements the subject tests the reimplementation, not the code.

   Facets:
   - golden:   stable [form-type name line] hits across representative
               sources (re-frame registrations, s/def, def-macros, plain
               calls, protocols, wrapper-nested defs)
   - property: over randomly assembled sources the subject is total, every
               hit is well-shaped, and hits stay within the indexer's
               handles (nested protocol methods excepted — not top-level, so
               the outline cannot carry them)
   - mutation: the pre-fix classifier (def-prefix gate only) and a
               keyword-blind classifier are both caught"
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [hive-carto.cartography.structural-grep :as g]
            [hive-shape.parse.forms :as pforms]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Fixtures — form snippets the walker must agree with the indexer about
;; =============================================================================

(def ^:private ns-form "(ns demo.subs\n  (:require [re-frame.core :as rf]))")

(def ^:private snippets
  "Each entry is ONE top-level form. Mixed on purpose: keyword-registered
   calls, def-macros known and unknown, heads that name nothing, and a
   wrapper-nested def."
  ["(rf/reg-sub :items (fn [db _] (:items db)))"
   "(rf/reg-sub :loading? (fn [db _] (:loading? db)))"
   "(rf/reg-event-db ::open-modal (fn [db _] db))"
   "(rf/reg-fx :navigate! (fn [_] nil))"
   "(s/def ::parcela int?)"
   "(defevent ::baz {:a 1})"
   "(defn helper [x] x)"
   "(defn- hidden [x y] (+ x y))"
   "(def answer 42)"
   "(defonce cache (atom {}))"
   "(deftest checks-invariant (is true))"
   "(defmulti area :shape)"
   "(defmethod area :square [s] (* s s))"
   "(defprotocol IPing (ping [this]))"
   "(comment :not-a-name)"
   "(println \"names nothing\")"
   "(println :also-a-name)"
   "(when true (defprotocol IGuarded (guard [this])))"])

(defn- source-of
  "Assemble a source string: ns form + the given snippets."
  [forms]
  (str/join "\n" (cons ns-form forms)))

;; =============================================================================
;; Contract subject — composes the real walker with the real projection
;; =============================================================================

(defn- contract*
  "Walk `source` with `filters` and report the hits alongside the verdict on
   whether they stay inside the indexer's addressable projection.

   Input:  {:source str :filters map|nil}
   Output: {:hits [{:form-type kw :name str :line int}] :conformal? bool}

   :conformal? is part of the RECORDED contract, not a test-local assertion —
   a golden diff on it means grep and carto scan have drifted apart again.

   Lives apart from the subject var on purpose: deftest-mutations rebinds
   `run-kwform-contract` via alter-var-root, so a mutant that reached the
   contract THROUGH that var would recurse into itself and blow the stack —
   scored as 'mutant killed' while proving nothing."
  [{:keys [source filters]}]
  (let [hits    (g/search-source source (or filters {}))
        handles (pforms/addressable-handles source)]
    {:hits       (mapv #(select-keys % [:form-type :name :line]) hits)
     :conformal? (every? (fn [{:keys [form-type name]}]
                           (or (= :defprotocol-method form-type)
                               (contains? handles [form-type name])))
                         hits)}))

(defn run-kwform-contract
  "Subject var: the contract as the golden/property facets call it."
  [input]
  (contract* input))

;; =============================================================================
;; Cases — golden
;; =============================================================================

(def ^:private registrations (subvec (vec snippets) 0 4))

(def ^:private cases
  {:re-frame-registrations
   {:source (source-of registrations) :filters {}}

   :reg-sub-form-type
   {:source (source-of registrations) :filters {:form-type :reg-sub}}

   :head-qualified-name
   {:source (source-of registrations) :filters {:name-pattern "reg-sub:loading?"}}

   :bare-keyword-name
   {:source (source-of registrations) :filters {:name-pattern "items"}}

   :namespaced-def-head
   {:source  (source-of ["(s/def ::parcela int?)" "(defevent ::baz {:a 1})"])
    :filters {}}

   :def-macros-and-calls
   {:source  (source-of ["(defn helper [x] x)" "(def answer 42)"
                         "(deftest checks-invariant (is true))"
                         "(comment :not-a-name)"
                         "(println \"names nothing\")"])
    :filters {}}

   :protocol-and-wrapper
   {:source  (source-of ["(defprotocol IPing (ping [this]))"
                         "(when true (defprotocol IGuarded (guard [this])))"])
    :filters {}}

   :everything      {:source (source-of snippets) :filters {}}
   :ns-pattern-miss {:source (source-of snippets) :filters {:ns-pattern "other.ns"}}
   :empty-source    {:source "" :filters {}}})

;; =============================================================================
;; Generators — random sources prove totality + conformality
;; =============================================================================

(def ^:private gen-source
  (gen/fmap source-of (gen/vector (gen/elements snippets) 0 8)))

(def ^:private gen-filters
  (gen/elements [{}
                 {:form-type :reg-sub}
                 {:form-type "reg-event-db"}
                 {:form-type #{:defn :def}}
                 {:name-pattern "items"}
                 {:name-pattern "reg-sub:items"}
                 {:name-pattern "*item*" :match-mode :glob}
                 {:ns-pattern "demo.subs"}
                 {:arity 1}]))

(def ^:private gen-case
  (gen/fmap (fn [[source filters]] {:source source :filters filters})
            (gen/tuple gen-source gen-filters)))

;; =============================================================================
;; Property predicate
;; =============================================================================

(defn- hits-conform?
  "Property predicate (receives OUTPUT). Every hit is well-shaped — a keyword
   form-type, a non-blank string name, a positive line — and the whole hit set
   stays inside the indexer's handles. A grep hit the index cannot address is
   the defect this contract exists to forbid."
  [{:keys [hits conformal?]}]
  (and (vector? hits)
       (true? conformal?)
       (every? (fn [{:keys [form-type name line]}]
                 (and (keyword? form-type)
                      (string? name)
                      (not (str/blank? name))
                      (pos-int? line)))
               hits)))

;; =============================================================================
;; Mutant classifiers — injected into the REAL walk via the *classifier* seam
;; =============================================================================

(defn- def-prefix-only-classifier
  "The pre-fix `classify-form`: a head counts only when its bare name starts
   with \"def\". `(name 'rf/reg-sub)` = \"reg-sub\", so every keyword-registered
   form vanishes — the original silent zero."
  [sym _kw-named?]
  (let [n (name sym)]
    (when (str/starts-with? n "def")
      (keyword n))))

(defn- keyword-blind-classifier
  "Admits def-prefixed heads AND the named table, but never consults
   `kw-named?` — the half-fix that classifies nothing new."
  [sym _kw-named?]
  (let [n (name sym)]
    (when (or (str/starts-with? n "def") (= "ns" n))
      (keyword n))))

(defn- with-classifier
  "Run the real contract with `f` bound as the walker's classifier. Goes
   through `contract*`, never the mutated subject var."
  [f input]
  (binding [g/*classifier* f]
    (contract* input)))

;; =============================================================================
;; Contract
;; =============================================================================

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta structural-grep-kwforms-contract
  hive-carto.cartography.structural-grep-kwforms-trifecta-test/run-kwform-contract
  {:golden-path   "test/golden/cartography/structural-grep/kwforms-classify.edn"
   :cases         cases
   :gen           gen-case
   :pred          hits-conform?
   :property-type :pred
   :num-tests     100
   :mutations
   [["def-prefix-only-classifier"
     (partial with-classifier def-prefix-only-classifier)]
    ["keyword-blind-classifier"
     (partial with-classifier keyword-blind-classifier)]]})
