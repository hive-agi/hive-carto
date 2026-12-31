;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.repository.granular-trifecta-test
  "Trifecta contract for the granular pure shaping helpers:
   normalize-semantic, locate-row, snippet-row.

   Facets:
   - golden: stable representative shapes across all three subjects,
     including the opaque qdrant ScoredPoint coercion path.
   - property: subjects are total (never throw) and obey shape +
     count-parity + envelope-flattening + opaque-coercion invariants.
   - mutation: a contract that returns the raw envelope (no flattening),
     throws on a ScoredPoint, drops the distance->score coercion, drops
     entry-ids wrapping, or loses tag-prefix stripping MUST be caught."
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.repository.granular :as g]))

;; =============================================================================
;; Fake opaque qdrant ScoredPoint surface (reify -> not a map -> opaque branch)
;; =============================================================================

(definterface IScoredPointLike
  (^Object getId [])
  (^Object getScore []))

(defn- opaque-sp
  [id score]
  (reify IScoredPointLike
    (getId [_] id)
    (getScore [_] score)
    Object
    (toString [_] (str "ScoredPoint{id=" id ", score=" score "}"))))

(defn- throwing-sp
  [id]
  (reify IScoredPointLike
    (getId [_] id)
    (getScore [_] (throw (ex-info "boom" {})))))

(defn- truly-opaque
  []
  (reify Object (toString [_] "weird")))

;; =============================================================================
;; Cases — each is {:op <subject> :in <input>}; the contract dispatches.
;; =============================================================================

(def ^:private cases
  {;; normalize-semantic
   :norm-envelope
   {:op :normalize
    :in {:success? true :count 2
         :results [{:id "e1" :distance 0.1 :_qname "a/b" :content "x"}
                   {:entry-id "e2" :score 0.5 :_qname "c/d" :content "y"}]}}
   :norm-bare-seq
   {:op :normalize
    :in [{:id "m1" :distance 0.25}]}
   :norm-opaque
   {:op :normalize
    :in [(opaque-sp "pt-1" 0.87) (opaque-sp "pt-2" 0.42)]}
   :norm-opaque-throws
   {:op :normalize
    :in [(throwing-sp "p9")]}
   :norm-opaque-unreadable
   {:op :normalize
    :in [(truly-opaque)]}
   :norm-empty-map
   {:op :normalize :in {}}
   :norm-nil
   {:op :normalize :in nil}
   :norm-scalar
   {:op :normalize :in 42}

   ;; locate-row
   :loc-full
   {:op :locate
    :in {:qn "a/b" :entry-id "e1"
         :location {:file "f.clj" :line 10 :col 2 :form-text "(defn b [])"}
         :snippet {:project-id "proj"}}}
   :loc-wraps-entry-id
   {:op :locate
    :in {:qn "x/y" :entry-id "e9" :location {:file "g.clj" :line 1 :col 1}}}
   :loc-keeps-entry-ids
   {:op :locate
    :in {:qn "p/q" :entry-id "e1" :entry-ids ["e1" "e2"] :location {:file "h.clj"}}}
   :loc-nil
   {:op :locate :in nil}
   :loc-bare-qn
   {:op :locate :in {:qn "n/m"}}

   ;; snippet-row
   :snip-full
   {:op :snippet
    :in {:id "e1" :content "(defn f [])" :project-id "proj"
         :tags ["carto" "qn:a/f" "ns:a" "form:defn" "vis:public" "file:a.clj" "line:42"]}}
   :snip-partial
   {:op :snippet
    :in {:id "e2" :content "x" :tags ["qn:b/g" "ns:b"]}}
   :snip-nil
   {:op :snippet :in nil}
   :snip-no-tags
   {:op :snippet :in {:id "e3" :content "y"}}
   :snip-bad-line
   {:op :snippet :in {:id "e4" :content "z" :tags ["line:notanum"]}}})

;; =============================================================================
;; Contract subject — the single var the trifecta mutates.
;; =============================================================================

(defn- real-dispatch
  "Direct dispatch to the real subjects. Mutants delegate pass-through ops here
   so they never self-recurse into the (alter-var-root'd) contract var."
  [{:keys [op in]}]
  (case op
    :normalize (g/normalize-semantic in)
    :locate    (g/locate-row in)
    :snippet   (g/snippet-row in)))

(defn run-granular-contract
  "Dispatch a case map across the three granular shaping subjects."
  [m]
  (real-dispatch m))

;; =============================================================================
;; Property facet
;; =============================================================================

(defn- contract-shape-ok?
  "Universal output-shape invariant (the trifecta :pred receives the SUBJECT's
   OUTPUT, not the input). normalize-semantic -> vec of {:entry-id ...} rows;
   locate-row / snippet-row -> a map or nil. Every shape any subject can emit
   must satisfy this, and a throw must never occur (totality)."
  [out]
  (cond
    (vector? out) (every? (fn [r] (and (map? r) (contains? r :entry-id))) out)
    (map? out)    true
    (nil? out)    true
    :else         false))

(def ^:private gen-norm-map-row
  (gen/hash-map
   :id (gen/one-of [gen/string-alphanumeric (gen/return nil)])
   :distance (gen/double* {:min 0.0 :max 2.0 :NaN? false :infinite? false})
   :_qname (gen/one-of [gen/string-alphanumeric (gen/return nil)])
   :content (gen/one-of [gen/string-ascii (gen/return nil)])))

(def ^:private gen-norm-input
  (gen/one-of
   [;; envelope of map rows
    (gen/fmap (fn [rows] {:success? true :count (count rows) :results rows})
              (gen/vector gen-norm-map-row 0 5))
    ;; bare seq of map rows
    (gen/vector gen-norm-map-row 0 5)
    ;; envelope of opaque scored points
    (gen/fmap (fn [pairs] {:results (mapv (fn [[i s]] (opaque-sp i s)) pairs)})
              (gen/vector (gen/tuple gen/string-alphanumeric
                                     (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false}))
                          0 4))
    ;; degenerate non-collection inputs
    (gen/elements [nil {} 42 "x" :kw])]))

(def ^:private gen-locate-input
  (gen/one-of
   [(gen/return nil)
    (gen/hash-map
     :qn gen/string-alphanumeric
     :entry-id (gen/one-of [gen/string-alphanumeric (gen/return nil)])
     :entry-ids (gen/one-of [(gen/vector gen/string-alphanumeric 0 3) (gen/return nil)])
     :location (gen/hash-map :file (gen/one-of [gen/string-ascii (gen/return nil)])
                             :line (gen/one-of [gen/nat (gen/return nil)])
                             :col (gen/one-of [gen/nat (gen/return nil)])))]))

(def ^:private gen-snippet-input
  (gen/one-of
   [(gen/return nil)
    (gen/hash-map
     :id gen/string-alphanumeric
     :content (gen/one-of [gen/string-ascii (gen/return nil)])
     :project-id (gen/one-of [gen/string-alphanumeric (gen/return nil)])
     :tags (gen/vector
            (gen/one-of
             [(gen/fmap #(str "qn:" %) gen/string-alphanumeric)
              (gen/fmap #(str "ns:" %) gen/string-alphanumeric)
              (gen/fmap #(str "line:" %) gen/nat)
              (gen/fmap #(str "line:" %) gen/string-alphanumeric)
              gen/string-ascii])
            0 6))]))

(def ^:private gen-case
  (gen/one-of
   [(gen/fmap (fn [in] {:op :normalize :in in}) gen-norm-input)
    (gen/fmap (fn [in] {:op :locate :in in}) gen-locate-input)
    (gen/fmap (fn [in] {:op :snippet :in in}) gen-snippet-input)]))

(defn- contract-pred
  "The trifecta :pred receives the SUBJECT's output (the framework applies the
   contract var to the generated case first). Assert the universal output-shape
   invariant; reaching here at all proves the subject did not throw (totality)."
  [out]
  (contract-shape-ok? out))

;; =============================================================================
;; Mutation / completeness assertions — invariants, not just shape.
;; =============================================================================

(defn- safe-run
  "Run the contract; a thrown exception becomes a sentinel value so a mutant
   that throws (e.g. on a ScoredPoint) is CAUGHT as a value mismatch by the
   `is =` assertions below rather than escaping as an uncaught test error.
   The real subjects never throw, so this is transparent for the original."
  [case-map]
  (try (run-granular-contract case-map)
       (catch Throwable t [::threw (.getMessage t)])))

(defn- assert-contract-cases
  []
  ;; --- normalize-semantic: envelope is FLATTENED (not the raw envelope) ---
  (let [out (safe-run (:norm-envelope cases))]
    (is (vector? out) "envelope must flatten to a vec")
    (is (= 2 (count out)) "count parity with :results")
    (is (= ["e1" "e2"] (mapv :entry-id out)) "entry-ids extracted from id/entry-id")
    ;; distance 0.1 -> score 1.0-0.1; explicit score 0.5 preserved
    (is (= 0.9 (:score (first out))) "distance coerced to score (1.0 - distance)")
    (is (= 0.5 (:score (second out))) "explicit score preserved")
    (is (= ["a/b" "c/d"] (mapv :qn out)) "qn read from :_qname")
    (is (not (contains? (set (keys (meta out))) :results))
        "must not surface the raw envelope"))
  ;; --- normalize-semantic: bare seq + distance coercion ---
  (let [out (safe-run (:norm-bare-seq cases))]
    (is (= [{:entry-id "m1" :score 0.75 :qn nil :content nil}] out)
        "bare seq row coerced; distance 0.25 -> score 0.75"))
  ;; --- normalize-semantic: OPAQUE ScoredPoint coercion (no throw) ---
  (let [out (safe-run (:norm-opaque cases))]
    (is (= [{:entry-id "pt-1" :score 0.87 :opaque true}
            {:entry-id "pt-2" :score 0.42 :opaque true}] out)
        "opaque ScoredPoint coerced to {:entry-id :score :opaque} via reflection")
    (is (every? :opaque out) "opaque rows flagged"))
  ;; --- normalize-semantic: ScoredPoint whose getScore throws degrades, never throws ---
  (let [out (safe-run (:norm-opaque-throws cases))]
    (is (= [{:entry-id "p9" :score nil :opaque true}] out)
        "throwing getScore degrades score->nil without throwing"))
  ;; --- normalize-semantic: object without getId -> rescue default, never throws ---
  (let [out (safe-run (:norm-opaque-unreadable cases))]
    (is (= [{:entry-id nil :score nil :opaque true}] out)
        "unreadable opaque object degrades to rescue default"))
  ;; --- normalize-semantic: degenerate inputs -> [] ---
  (is (= [] (safe-run (:norm-empty-map cases))) "empty map -> []")
  (is (= [] (safe-run (:norm-nil cases))) "nil -> []")
  (is (= [] (safe-run (:norm-scalar cases))) "scalar -> []")

  ;; --- locate-row: full projection + entry-ids wrapping ---
  (let [out (safe-run (:loc-full cases))]
    (is (= {:qn "a/b" :entry-id "e1" :entry-ids ["e1"]
            :file "f.clj" :line 10 :col 2 :form-text "(defn b [])"
            :project-id "proj"} out)
        "full locate row projected, location/snippet flattened"))
  (let [out (safe-run (:loc-wraps-entry-id cases))]
    (is (= ["e9"] (:entry-ids out)) "lone entry-id wrapped into entry-ids vec"))
  (let [out (safe-run (:loc-keeps-entry-ids cases))]
    (is (= ["e1" "e2"] (:entry-ids out)) "explicit entry-ids preserved (not overwritten)"))
  (is (nil? (safe-run (:loc-nil cases))) "nil resolution -> nil")
  (let [out (safe-run (:loc-bare-qn cases))]
    (is (nil? (:entry-ids out)) "no entry-id/entry-ids -> entry-ids nil")
    (is (= "n/m" (:qn out)) "qn passed through"))

  ;; --- snippet-row: tag-prefix stripping + line parse ---
  (let [out (safe-run (:snip-full cases))]
    (is (= {:entry-id "e1" :qn "a/f" :ns "a" :form-type "defn"
            :visibility "public" :file "a.clj" :line 42
            :content "(defn f [])" :project-id "proj"} out)
        "all tag prefixes stripped; line parsed to long"))
  (let [out (safe-run (:snip-partial cases))]
    (is (= "b/g" (:qn out)) "qn: prefix stripped")
    (is (= "b" (:ns out)) "ns: prefix stripped")
    (is (nil? (:line out)) "missing line: tag -> line nil"))
  (is (nil? (safe-run (:snip-nil cases))) "nil entry -> nil")
  (let [out (safe-run (:snip-bad-line cases))]
    (is (nil? (:line out)) "unparseable line: -> nil (parse-long)")))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta granular-shaping-contract
  hive-carto.cartography.repository.granular-trifecta-test/run-granular-contract
  {:golden-path "test/golden/cartography/repository/granular/shaping-contract.edn"
   :cases       cases
   :gen         gen-case
   :pred        contract-pred
   :property-type :pred
   :num-tests   200
   :mutations
   [["raw-envelope-not-flattened"
     (fn [{:keys [op in] :as c}]
       (if (= op :normalize) in (real-dispatch c)))]
    ["throws-on-scored-point"
     (fn [{:keys [op in] :as c}]
       (if (and (= op :normalize) (sequential? in))
         (mapv (fn [row]
                 (if (map? row)
                   {:entry-id (or (:id row) (:entry-id row)) :score (:score row)}
                   (throw (ex-info "boom on ScoredPoint" {}))))
               in)
         (real-dispatch c)))]
    ["drops-distance-score-coercion"
     (fn [{:keys [op] :as c}]
       (let [out (real-dispatch c)]
         (if (= op :normalize)
           (mapv #(assoc % :score nil) out)
           out)))]
    ["drops-entry-ids-wrapping"
     (fn [{:keys [op] :as c}]
       (let [out (real-dispatch c)]
         (if (= op :locate) (dissoc out :entry-ids) out)))]
    ["loses-tag-prefix-stripping"
     (fn [{:keys [op in] :as c}]
       (if (= op :snippet)
         (when in {:entry-id (:id in) :qn nil :ns nil :form-type nil
                   :visibility nil :file nil :line nil
                   :content (:content in) :project-id (:project-id in)})
         (real-dispatch c)))]]
   :assert assert-contract-cases})
