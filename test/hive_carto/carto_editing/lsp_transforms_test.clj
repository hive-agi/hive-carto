;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.carto-editing.lsp-transforms-test
  "Coverage for the vendored clojure-lsp micro-refactor port. Results are
   compared as PARSED data (edn/read-string) so assertions pin the refactor
   semantics, not rewrite-clj's exact whitespace. `apply-edits` offset math is
   pinned directly (single-line, multi-line, multi-edit end-first splicing)."
  (:require [clojure.test :refer [deftest is testing are]]
            [clojure.edn :as edn]
            [hive-carto.carto-editing.lsp-transforms :as lt]))

(defn- transform
  "edits-at + apply-edits; nil when the transform is not applicable."
  [source line col kw]
  (when-let [edits (not-empty (lt/edits-at source line col kw))]
    (lt/apply-edits source edits)))

;; =============================================================================
;; transforms — parsed-result semantics
;; =============================================================================

(deftest transforms-produce-expected
  (testing "each transform yields the expected form (compared as data)"
    (are [expected src line col kw]
         (= expected (edn/read-string (transform src line col kw)))
      '(-> (get m :k) (assoc :a 1))                  "(assoc (get m :k) :a 1)"                  1 1 "thread-first"
      '(->> 1 (assoc (get m :k) :a))                 "(assoc (get m :k) :a 1)"                  1 1 "thread-last"
      '(->> xs (filter odd?) (map inc) (reduce + 0)) "(reduce + 0 (map inc (filter odd? xs)))"  1 1 "thread-last-all"
      '(-> a b c)                                    "(c (b a))"                                1 1 "thread-first-all"
      '#{1 2 3}                                      "[1 2 3]"                                  1 1 "cycle-coll")))

(deftest transforms-work-inside-a-def
  (testing "offset math is correct when the target sits on a later line"
    (is (= '(defn f [m] (-> (get m :k) (assoc :a 1)))
           (edn/read-string
            (transform "(defn f [m]\n  (assoc (get m :k) :a 1))" 2 3 "thread-first"))))))

(deftest unwind-transforms
  (testing "unwind-thread peels exactly one step"
    (are [expected src kw]
         (= expected (edn/read-string (transform src 1 1 kw)))
      '(-> (f x a) (g b))                            "(-> x (f a) (g b))"   "unwind-thread"
      '(->> (f a x) (g b))                           "(->> x (f a) (g b))"  "unwind-thread"
      '(f x)                                         "(-> x f)"             "unwind-thread"
      '(f x a)                                       "(-> x (f a))"         "unwind-thread"))
  (testing "unwind-all peels to the nested call"
    (are [expected src kw]
         (= expected (edn/read-string (transform src 1 1 kw)))
      '(g (f x a) b)                                 "(-> x (f a) (g b))"   "unwind-all"
      '(c (b a))                                     "(-> a b c)"           "unwind-all"
      '(reduce + 0 (map inc (filter odd? xs)))
      "(->> xs (filter odd?) (map inc) (reduce + 0))" "unwind-all"))
  (testing "some-> and some->> thread from the same positions"
    (is (= '(f x a) (edn/read-string (transform "(some-> x (f a))" 1 1 "unwind-all"))))
    (is (= '(f a x) (edn/read-string (transform "(some->> x (f a))" 1 1 "unwind-all"))))))

;; The property that pins the semantics: unwinding is the LEFT INVERSE of
;; threading, so a thread-all followed by unwind-all must return the original
;; form. Any drift in either direction breaks this without needing a golden.
(deftest unwind-all-inverts-thread-all
  (testing "unwind-all . thread-*-all = identity (as parsed data)"
    (are [src kw]
         (= (edn/read-string src)
            (edn/read-string (transform (transform src 1 1 kw) 1 1 "unwind-all")))
      "(reduce + 0 (map inc (filter odd? xs)))" "thread-last-all"
      "(c (b a))"                               "thread-first-all"
      "(assoc (get m :k) :a 1)"                 "thread-first"
      "(g (f x a) b)"                           "thread-first-all")))

(deftest cycle-if-transform
  (testing "if <-> cond, both directions"
    (is (= '(cond (pos? x) :a :else :b)
           (edn/read-string (transform "(if (pos? x) :a :b)" 1 1 "cycle-if"))))
    (is (= '(if (pos? x) :a :b)
           (edn/read-string (transform "(cond (pos? x) :a :else :b)" 1 1 "cycle-if")))))
  (testing "cycling twice is the identity"
    (is (= '(if (pos? x) :a :b)
           (edn/read-string
            (transform (transform "(if (pos? x) :a :b)" 1 1 "cycle-if") 1 1 "cycle-if"))))))

(deftest drag-transforms
  (testing "sequential collections swap single elements"
    (are [expected src line col kw]
         (= expected (edn/read-string (transform src line col kw)))
      '[b a c] "[a b c]" 1 2 "drag-forward"
      '[b a c] "[a b c]" 1 4 "drag-backward"
      '(f b a) "(f a b)" 1 4 "drag-forward"))
  (testing "a map drags whole key/value PAIRS"
    (is (= '{:b 2 :a 1} (edn/read-string (transform "{:a 1 :b 2}" 1 2 "drag-forward"))))
    (testing "and the cursor may sit on the value"
      (is (= '{:b 2 :a 1} (edn/read-string (transform "{:a 1 :b 2}" 1 5 "drag-forward"))))))
  (testing "dragging back and forth restores the original order"
    (is (= '[a b c]
           (edn/read-string
            (transform (transform "[a b c]" 1 2 "drag-forward") 1 4 "drag-backward"))))))

;; =============================================================================
;; edits-at — guards
;; =============================================================================

(deftest edits-at-guards
  (testing "unknown transform -> nil"
    (is (nil? (lt/edits-at "(assoc m :a 1)" 1 1 "no-such-transform"))))
  (testing "not applicable (def is thread-invalid) -> empty edits"
    (is (= [] (lt/edits-at "(def x 1)" 1 6 "thread-first"))))
  (testing "unwinding a form that is not a thread -> no edits"
    (is (empty? (lt/edits-at "(assoc m :a 1)" 1 1 "unwind-thread")))
    (is (empty? (lt/edits-at "(assoc m :a 1)" 1 1 "unwind-all"))))
  (testing "cycle-if refuses shapes it could not round-trip"
    (is (empty? (lt/edits-at "(if c a)" 1 1 "cycle-if")))
    (is (empty? (lt/edits-at "(cond a b c d)" 1 1 "cycle-if")))
    (is (empty? (lt/edits-at "(foo 1 2)" 1 1 "cycle-if"))))
  (testing "drag at the edge of its collection -> no edits"
    (is (empty? (lt/edits-at "[a b c]" 1 6 "drag-forward")))
    (is (empty? (lt/edits-at "[a b c]" 1 2 "drag-backward"))))
  (testing "registry lists the available transforms"
    (is (= ["cycle-coll" "cycle-if" "drag-backward" "drag-forward"
            "thread-first" "thread-first-all" "thread-last" "thread-last-all"
            "unwind-all" "unwind-thread"]
           (lt/transform-names)))))

;; =============================================================================
;; apply-edits — offset math (the seam that maps :range -> char splice)
;; =============================================================================

(deftest apply-edits-offset-math
  (testing "single-line range replacement (:end-col exclusive)"
    (is (= "(a X (c))"
           (lt/apply-edits "(a (b) (c))"
                           [{:range {:row 1 :col 4 :end-row 1 :end-col 7} :new-text "X"}]))))
  (testing "range that spans a newline is addressed by row+col"
    (is (= "line1\nZZ\nline3"
           (lt/apply-edits "line1\nAB\nline3"
                           [{:range {:row 2 :col 1 :end-row 2 :end-col 3} :new-text "ZZ"}]))))
  (testing "multiple disjoint edits are spliced end-first so offsets stay valid"
    (is (= "X-Y"
           (lt/apply-edits "aa-bb"
                           [{:range {:row 1 :col 1 :end-row 1 :end-col 3} :new-text "X"}
                            {:range {:row 1 :col 4 :end-row 1 :end-col 6} :new-text "Y"}]))))
  (testing "empty edit set is a no-op"
    (is (= "unchanged" (lt/apply-edits "unchanged" [])))))
