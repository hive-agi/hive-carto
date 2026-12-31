;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.vectordb-facade-trifecta-test
  "Trifecta contract for id coercion on the delete path
   (hive-carto.cartography.vectordb-facade/distinct-ids).

   CARTO-GHOST-INDEX: `delete-file` could not reap a deleted file's entries.
   The coercion in front of the store was `(vec (distinct ids))`, which is
   total over collections but throws on a single bare id — and the throw was
   swallowed by a rescue returning a constant, so four remedies were attempted
   against an erased diagnosis.

   `distinct-ids` is therefore pinned as TOTAL: every accepted shape has a
   defined answer, and no input reaches the store as something it must guess at.

   Facets:
   - golden: pinned output for each accepted input shape
   - property: totality + idempotence + dedupe, over mixed generated inputs
   - mutation: the pre-fix coercion and the shapes it silently mishandled
     MUST be caught"
  (:require [clojure.test :refer [is]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.vectordb-facade :as facade]))

;; ---------------------------------------------------------------------------
;; One input per accepted shape. `:bare-id` is what broke the delete path.
;; ---------------------------------------------------------------------------

(def ^:private cases
  {:nil          nil
   :empty-vec    []
   :empty-set    #{}
   :bare-id      "id-1"
   :bare-keyword :id-1
   :vector       ["a" "b" "c"]
   :vector-dupes ["a" "b" "a" "c" "b"]
   :set          #{"a"}
   :seq          '("a" "b" "a")
   :lazy-seq     (map str [1 2 1])
   :nested-nils  ["a" nil "a"]})

(defn- raw-distinct-ids
  "Plain projection. Mutants reference this, never the subject var."
  [ids]
  {:ids (facade/distinct-ids ids)})

(defn run-distinct-ids-contract
  "Deterministic distinct-ids, wrapped in a map so the mutation facet derives
   from a required key rather than a bare vector."
  [ids]
  (raw-distinct-ids ids))

(defn- distinct-ids-shape-ok?
  "Totality and dedupe: always a vector, never with a repeat."
  [{:keys [ids]}]
  (and (vector? ids)
       (= (count ids) (count (distinct ids)))))

(def ^:private gen-ids
  "Mixed shapes: collections with duplicates, bare ids, and nil — the three
   classes the pre-fix coercion handled inconsistently."
  (gen/one-of
   [(gen/return nil)
    gen/string-alphanumeric
    (gen/vector (gen/elements ["a" "b" "c"]) 0 6)
    (gen/set (gen/elements ["a" "b" "c"]))
    (gen/fmap seq (gen/vector (gen/elements ["a" "b"]) 1 4))]))

(defn- assert-distinct-ids-cases
  []
  ;; THE regression: a single bare id is lifted, not exploded and not thrown on.
  (is (= {:ids ["id-1"]} (run-distinct-ids-contract "id-1"))
      "a bare id is lifted to a singleton, never destructured")
  (is (= {:ids [:id-1]} (run-distinct-ids-contract :id-1)))
  ;; nil is the empty request, not a singleton [nil].
  (is (= {:ids []} (run-distinct-ids-contract nil))
      "nil deletes nothing; it is not an id")
  (is (= {:ids []} (run-distinct-ids-contract [])))
  (is (= {:ids []} (run-distinct-ids-contract #{})))
  ;; Collections keep order and drop repeats.
  (is (= {:ids ["a" "b" "c"]} (run-distinct-ids-contract ["a" "b" "c"])))
  (is (= {:ids ["a" "b" "c"]} (run-distinct-ids-contract ["a" "b" "a" "c" "b"]))
      "duplicates collapse, first occurrence wins")
  (is (= {:ids ["a" "b"]} (run-distinct-ids-contract '("a" "b" "a"))))
  ;; INVARIANT (totality): every accepted shape yields a vector, no throw.
  (is (every? #(vector? (:ids (run-distinct-ids-contract %))) (vals cases))
      "total over every accepted shape")
  ;; INVARIANT (idempotence): re-coercing a coerced result changes nothing.
  (is (every? (fn [x]
                (let [out (:ids (run-distinct-ids-contract x))]
                  (= out (:ids (run-distinct-ids-contract out)))))
              (vals cases))
      "idempotent"))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftrifecta distinct-ids-contract
  hive-carto.cartography.vectordb-facade-trifecta-test/run-distinct-ids-contract
  {:golden-path "test/golden/cartography/vectordb-facade/distinct-ids.edn"
   :cases       cases
   :gen         gen-ids
   :pred        distinct-ids-shape-ok?
   :property-type :pred
   :num-tests   300
   :mutations
   [["no-dedupe"
     ;; Sends the store repeated ids; the second delete of an id reports a
     ;; failure that reads as a real one.
     (fn [ids] {:ids (cond (nil? ids) [] (coll? ids) (vec ids) :else [ids])})]
    ["nil-is-an-id"
     ;; The pre-fix shape for nil: a request to delete nothing became a
     ;; request to delete the entry named nil.
     (fn [ids] {:ids (if (coll? ids) (into [] (distinct) ids) [ids])})]
    ["bare-id-dropped"
     ;; Silently deletes nothing for a single-id call — the ghost-index shape,
     ;; where the reap reported success and reaped zero.
     (fn [ids] {:ids (if (coll? ids) (into [] (distinct) ids) [])})]
    ["string-exploded"
     ;; What `(vec (distinct ids))` does to a bare string id: one delete per
     ;; character.
     (fn [ids] {:ids (if (coll? ids)
                       (into [] (distinct) ids)
                       (vec (distinct (str ids))))})]]
   :assert assert-distinct-ids-cases})

(comment
  (clojure.test/run-tests 'hive-carto.cartography.vectordb-facade-trifecta-test))
