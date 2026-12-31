;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.lsp-transforms-contract-test
  "Contract-driven facets for `carto-editing.lsp-transforms`, read back from
   its own `m/=>` contracts through `contract-io`.

   `Zloc`'s generator is a pool of every position in a small corpus (calls,
   threads, if/cond, collections, map pairs, a bare token), so each
   transform meets both inputs it rewrites and inputs it refuses.
   `SourceWithEdits` generates `apply-edits` input from `edits-at` itself, so
   the round-trip relations below run on edits the tool really emits.
   `lsp-transforms-test` keeps the hand-written rewrite examples."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :as hst]
            [rewrite-clj.zip :as z]
            [hive-carto.carto-editing.lsp-transforms :as lt]
            [hive-carto.test-support.contract-io :as cio]))

(defn- parses? [s]
  (try (some? (z/of-string s)) (catch Exception _ false)))

;; =============================================================================
;; Edit pipeline: edits-at -> apply-edits
;; =============================================================================

;; THEOREM: every edit edits-at answers is LSP-shaped, and applying them to
;; the same source yields parseable Clojure; an unknown transform answers nil.
(hst/deftrifecta-from-schema edits-at-yields-applicable-edits
  lt/edits-at
  {:in  (cio/in #'lt/edits-at)
   :out (cio/out #'lt/edits-at)
   :rel (fn [[source _line _col t] out]
          (cond
            (not (contains? lt/registry (keyword t))) (nil? out)
            (nil? out) true
            :else (parses? (lt/apply-edits source out))))
   :golden-path "test/golden/carto/lsp-transforms-edits-at.edn"
   :n-cases 8
   :num-tests 300})

;; THEOREM: apply-edits with no edits is the identity, and with an edit it
;; splices the new text in place of exactly the range.
(hst/deftrifecta-from-schema apply-edits-splices-the-range
  lt/apply-edits
  {:in  (cio/in #'lt/apply-edits)
   :out (cio/out #'lt/apply-edits)
   :rel (fn [[source edits] out]
          (if (empty? edits)
            (= out source)
            (let [{{:keys [col end-col]} :range t :new-text} (first edits)]
              (= out (str (subs source 0 (dec col)) t (subs source (dec end-col)))))))
   :golden-path "test/golden/carto/lsp-transforms-apply-edits.edn"
   :n-cases 8
   :num-tests 300})

;; =============================================================================
;; Collection + conditional toggles
;; =============================================================================

;; THEOREM: cycle-coll applies exactly to collections, and four cycles bring
;; a collection back to its own text.
(hst/deftrifecta-from-schema cycle-coll-has-period-four
  lt/cycle-coll
  {:in  (cio/in #'lt/cycle-coll)
   :out (cio/out #'lt/cycle-coll)
   :rel (fn [[zl] out]
          (let [coll? (contains? #{:list :vector :set :map} (z/tag zl))]
            (if-not coll?
              (nil? out)
              (let [step (fn [l] (:loc (first (lt/cycle-coll l))))]
                (= (z/string zl) (z/string (nth (iterate step zl) 4)))))))
   :num-tests 200})

;; THEOREM: cycle-if is its own inverse on every form it toggles.
(hst/deftrifecta-from-schema cycle-if-is-an-involution
  lt/cycle-if
  {:in  (cio/in #'lt/cycle-if)
   :out (cio/out #'lt/cycle-if)
   :rel (fn [[zl] out]
          (or (nil? out)
              (let [once (:loc (first out))
                    back (:loc (first (lt/cycle-if once)))]
                (= (z/sexpr (#'lt/enclosing-list zl)) (z/sexpr back)))))
   :num-tests 200})

(deftest cycle-if-round-trips-if-and-cond
  (doseq [src ["(if c a b)" "(cond c a :else b)"]]
    (let [zl   (z/of-string src {:track-position? true})
          once (:loc (first (lt/cycle-if zl)))
          back (:loc (first (lt/cycle-if once)))]
      (is (not= src (z/string once)))
      (is (= src (z/string back)))))
  (testing "shapes the toggle would not round-trip are refused"
    (is (nil? (lt/cycle-if (z/of-string "(if c a)"))))
    (is (nil? (lt/cycle-if (z/of-string "(cond a 1 b 2 :else 3)"))))
    (is (nil? (lt/cycle-if (z/of-string "[1 2]"))))))

;; =============================================================================
;; Threading: thread-*-all <-> unwind-all
;; =============================================================================

;; THEOREM: unwind-all applies exactly inside a threading form, and leaves a
;; form with no threading op at its top.
(hst/deftrifecta-from-schema unwind-all-leaves-no-thread
  lt/unwind-all
  {:in  (cio/in #'lt/unwind-all)
   :out (cio/out #'lt/unwind-all)
   :rel (fn [[_zl] out]
          (or (nil? out)
              (let [top (z/sexpr (:loc (first out)))]
                (not (and (seq? top) (contains? '#{-> ->> some-> some->>} (first top)))))))
   :num-tests 200})

(deftest threading-round-trips
  (doseq [[src thread] [["(f (g (h x)))" lt/thread-first-all]
                        ["(f a (g b (h c x)))" lt/thread-last-all]]]
    (let [zl       (z/of-string src {:track-position? true})
          threaded (:loc (first (thread zl)))
          unwound  (:loc (first (lt/unwind-all threaded)))]
      (is (= (z/sexpr (z/of-string src)) (z/sexpr unwound)) src))))

;; =============================================================================
;; Drag + predicates
;; =============================================================================

;; THEOREM: a drag permutes its parent's children and never changes how
;; many there are.
(hst/deftrifecta-from-schema drag-forward-permutes-the-parent
  lt/drag-forward
  {:in  (cio/in #'lt/drag-forward)
   :out (cio/out #'lt/drag-forward)
   :rel (fn [[zl] out]
          (or (nil? out)
              (let [before (z/sexpr (z/up zl))
                    after  (z/sexpr (:loc (first out)))]
                (and (= (count before) (count after))
                     (= (frequencies (if (map? before) (seq before) before))
                        (frequencies (if (map? after) (seq after) after)))))))
   :num-tests 200})

(deftest drag-is-reversible-and-pairwise-in-maps
  (let [zl   (-> (z/of-string "[1 2 3]" {:track-position? true}) z/down)
        fwd  (:loc (first (lt/drag-forward zl)))]
    (is (= "[2 1 3]" (z/string fwd)))
    (is (nil? (lt/drag-backward zl)) "the first element has no left sibling"))
  (let [zl (-> (z/of-string "{:a 1 :b 2}" {:track-position? true}) z/down z/right)]
    (is (= "{:b 2 :a 1}" (z/string (:loc (first (lt/drag-forward zl)))))
        "a cursor on a value drags its pair")))

(deftest helpers-and-registry
  (is (= (vec (sort (map name (keys lt/registry)))) (lt/transform-names)))
  (is (true? (lt/single-child? (z/of-string "(f)"))))
  (is (false? (lt/single-child? (z/of-string "(f x)"))))
  (is (= "[1 3]" (z/string (z/up (lt/raise (-> (z/of-string "[1 [2 3 4]]") z/down z/right z/down z/right)))))
      "raise drops the siblings")
  (is (= "[x]" (z/string (lt/wrap-around (z/of-string "x") :vector))))
  (is (= [{:range {:row 1} :new-text ""}] (lt/result [{:range {:row 1} :loc nil}])))
  (is (true? (lt/can-thread? (-> (z/of-string "(f (g x))") z/down z/right))))
  (is (false? (lt/can-thread? (z/of-string "(defn f [] 1)")))))

;; =============================================================================
;; The gate
;; =============================================================================

(deftest-contract-coverage every-lsp-transform-is-contracted
  {:paths  ["src/hive_carto/carto_editing/lsp_transforms.clj"]
   :exempt {}})
