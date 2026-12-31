(ns hive-carto.merge-test
  "Form-level three-way merge + scope-diff. The oracle is read-value equality,
   so a reformat is provably a non-change, the property a line merge lacks."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.merge :as mrg]
            [clojure.string :as str]
            [clojure.set :as set]))

;; =============================================================================
;; equivalence
;; =============================================================================

(deftest equivalent-ignores-formatting
  (testing "whitespace, indentation and comments do not count"
    (is (mrg/equivalent? "(defn f [x] (+ x 1))"
                         "(defn f\n  [x]\n  (+ x 1))"))
    (is (mrg/equivalent? "(defn f [x] (+ x 1)) ;; trailing"
                         "(defn f [x] (+ x 1))"))
    (is (not (mrg/equivalent? "(defn f [x] (+ x 1))"
                              "(defn f [x] (+ x 2))"))))
  (testing "unreadable strings fall back to byte-identity"
    (is (mrg/equivalent? "(defn broken [" "(defn broken ["))
    (is (not (mrg/equivalent? "(defn broken [" "(defn broken [ ")))))

;; =============================================================================
;; single-form three-way truth table
;; =============================================================================

(def ^:private b "(def x 1)")

(deftest merge-form-truth-table
  (testing "neither side moved -> unchanged"
    (is (= {:resolution :unchanged :value b} (mrg/merge-form b b b))))
  (testing "only ours moved -> ours"
    (is (= :ours (:resolution (mrg/merge-form b "(def x 2)" b)))))
  (testing "only theirs moved -> theirs"
    (is (= :theirs (:resolution (mrg/merge-form b b "(def x 3)")))))
  (testing "both moved alike -> both-same (formatting-insensitive)"
    (let [r (mrg/merge-form b "(def x 9)" "(def   x   9)")]
      (is (= :both-same (:resolution r)))
      (is (= "(def x 9)" (:value r)))))
  (testing "both moved differently -> conflict, carrying all three"
    (let [r (mrg/merge-form b "(def x 2)" "(def x 3)")]
      (is (= :conflict (:resolution r)))
      (is (= {:base b :ours "(def x 2)" :theirs "(def x 3)"} (:value r)))))
  (testing "a reformat on one side alone is NOT a conflict"
    (is (= :theirs (:resolution (mrg/merge-form b "(def    x 1)" "(def x 5)"))))
    (is (= "(def x 5)" (:value (mrg/merge-form b "(def    x 1)" "(def x 5)"))))))

(deftest merge-form-handles-absence
  (testing "added on one side only"
    (is (= {:resolution :ours :value "(def n 1)"}
           (mrg/merge-form nil "(def n 1)" nil)))
    (is (= {:resolution :theirs :value "(def n 1)"}
           (mrg/merge-form nil nil "(def n 1)"))))
  (testing "deleted by one side only -> that side, value nil"
    (is (= {:resolution :ours :value nil} (mrg/merge-form b nil b)))
    (is (= {:resolution :theirs :value nil} (mrg/merge-form b b nil))))
  (testing "both added the same form -> both-same"
    (is (= :both-same (:resolution (mrg/merge-form nil "(def n 1)" "(def n 1)")))))
  (testing "both deleted the same form -> both-same, value nil"
    (is (= {:resolution :both-same :value nil} (mrg/merge-form b nil nil))))
  (testing "one deletes, the other changes -> conflict"
    (is (= :conflict (:resolution (mrg/merge-form b nil "(def x 9)"))))))

;; =============================================================================
;; scope merge
;; =============================================================================

(deftest merge-forms-over-a-scope
  (let [base   {"a/one"   "(def one 1)"   "a/two" "(def two 2)" "a/three" "(def three 3)"
                "a/four"  "(def four 4)"  "a/five" "(def five 5)"}
        ;; ours: changed one, kept two/three, changed four, kept five, added new
        ours   {"a/one"   "(def one 100)" "a/two" "(def two 2)" "a/three" "(def three 3)"
                "a/four"  "(def four 44)" "a/five" "(def five 5)" "a/new" "(def new 0)"}
        ;; theirs: kept one, changed two, kept three, changed four, DELETED five
        theirs {"a/one"   "(def one 1)"   "a/two" "(def two 22)" "a/three" "(def three 3)"
                "a/four"  "(def four 444)"}
        r (mrg/merge-forms base ours theirs)]
    (testing "one side changed, the other untouched -> that side wins, into :merged"
      (is (= "(def one 100)" (get-in r [:merged "a/one"])) "ours changed one")
      (is (= "(def two 22)"  (get-in r [:merged "a/two"])) "theirs changed two")
      (is (= "(def new 0)"   (get-in r [:merged "a/new"])) "ours added new"))
    (testing "both untouched -> unchanged"
      (is (= :unchanged (get-in r [:resolutions "a/three"]))))
    (testing "both changed differently -> conflict carrying all three, not in :merged"
      (is (= {:base "(def four 4)" :ours "(def four 44)" :theirs "(def four 444)"}
             (get-in r [:conflicts "a/four"])))
      (is (not (contains? (:merged r) "a/four"))))
    (testing "one side deleted, the other untouched -> deleted, omitted from :merged"
      (is (= :theirs (get-in r [:resolutions "a/five"])))
      (is (not (contains? (:merged r) "a/five"))))
    (testing "counts and cleanliness"
      (is (false? (:clean? r)))
      (is (= 1 (get-in r [:stats :conflict])))
      (is (= 6 (get-in r [:stats :total]))))))

(deftest merge-forms-clean-when-sides-are-disjoint
  (let [base   {"a/x" "(def x 1)"}
        ours   {"a/x" "(def x 1)" "a/y" "(def y 2)"}
        theirs {"a/x" "(def x 1)" "a/z" "(def z 3)"}
        r (mrg/merge-forms base ours theirs)]
    (is (:clean? r) "different forms added on each side never conflict")
    (is (= "(def y 2)" (get-in r [:merged "a/y"])))
    (is (= "(def z 3)" (get-in r [:merged "a/z"])))))

;; =============================================================================
;; scope diff
;; =============================================================================

(deftest diff-forms-by-meaning
  (let [before {"a/x" "(def x 1)" "a/y" "(def y 2)" "a/z" "(def z 3)"}
        after  {"a/x" "(def   x   1)"                "a/z" "(def z 30)" "a/w" "(def w 4)"}
        d (mrg/diff-forms before after)]
    (is (= #{"a/w"} (:added d)))
    (is (= #{"a/y"} (:removed d)))
    (is (= #{"a/z"} (:changed d)) "z changed value")
    (is (= #{"a/x"} (:unchanged d)) "x only reformatted -> unchanged")))

;; =============================================================================
;; properties
;; =============================================================================

(def ^:private gen-form
  (gen/elements ["(def x 1)" "(def x 2)" "(defn f [a] a)" "(defn f [a] (inc a))"
                 "{:k 1}" "[1 2 3]" nil]))

(defn- reformat
  "A meaning-preserving reformat of a source string: double the inner spaces.
   nil and unreadable strings are returned unchanged."
  [s]
  (if (and (string? s) (not= :hive-carto.merge/unreadable (mrg/read-form s)))
    (str/replace s " " "  ")
    s))

(defspec reformatting-one-side-never-conflicts 300
  (prop/for-all [base gen-form
                 theirs gen-form]
    ;; ours is base, only reformatted. Whatever theirs does, ours "did nothing",
    ;; so the merge must take theirs (or stay unchanged) and never conflict.
    (let [r (mrg/merge-form base (reformat base) theirs)]
      (not= :conflict (:resolution r)))))

(defspec merge-is-symmetric-in-ours-and-theirs 300
  (prop/for-all [base gen-form
                 ours gen-form
                 theirs gen-form]
    ;; swapping the two edits swaps :ours<->:theirs and mirrors a conflict's
    ;; :ours/:theirs, so a clean merge stays clean under the swap.
    (let [a (mrg/merge-form base ours theirs)
          b (mrg/merge-form base theirs ours)]
      (= (= :conflict (:resolution a))
         (= :conflict (:resolution b))))))

(defspec diff-is-a-total-partition 200
  (prop/for-all [before (gen/map (gen/elements ["a/1" "a/2" "a/3" "a/4"]) gen-form)
                 after  (gen/map (gen/elements ["a/1" "a/2" "a/3" "a/4"]) gen-form)]
    ;; the four buckets cover the whole universe and are pairwise disjoint.
    (let [{:keys [added removed changed unchanged]} (mrg/diff-forms before after)
          buckets  [added removed changed unchanged]
          universe (into #{} (concat (keys before) (keys after)))]
      (and (= universe (apply set/union buckets))
           (= (count universe) (reduce + (map count buckets)))))))
