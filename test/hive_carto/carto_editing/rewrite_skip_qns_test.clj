(ns hive-carto.carto-editing.rewrite-skip-qns-test
  "The per-form guards: a qn named in :skip-qns is never edited, and a :to that
   refers to the form it replaces is refused.

   Measured 2026-08-03: a rewrite carrying
   :skip-qns [\"hive-emacs.tools.emacs/*eval-fn*\"] rewrote that very def and
   reported it under :hits with replacements 1, turning a new dynamic var into

       (def ^:dynamic *eval-fn* (fn ([code] (*eval-fn* code)) ...))

   infinite self-recursion. Every test here runs against fixtures this test
   creates in a temp directory: no real repository is ever rewritten."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.rewrite :as rw]))

;; ----------------------------------------------------------------- fixtures

(def ^:private eval-fn-source
  (str "(ns fixture.emacs)\n\n"
       "(def ^:dynamic *eval-fn* (fn ([code] (old-eval code))))\n\n"
       "(defn caller [code] (old-eval code))\n"))

(defn- temp-file!
  "Write `source` to a fresh temp .clj file and return its path."
  [source]
  (let [dir (java.nio.file.Files/createTempDirectory
              "rewrite-skip-test-"
              (into-array java.nio.file.attribute.FileAttribute []))
        f   (io/file (str dir) "fixture.clj")]
    (spit f source)
    (.getPath f)))

(defn- hits-of [result] (set (map :qn (:hits result))))
(defn- skipped-of [result] (set (map :qn (:skipped result))))

;; ------------------------------------------------------- the original defect

(deftest a-skipped-qn-is-neither-edited-nor-counted-as-a-hit
  (let [file (temp-file! eval-fn-source)
        spec {:where {:pattern '(old-eval ?code)}
              :to '(*eval-fn* ?code)
              :skip-qns ["fixture.emacs/*eval-fn*"]}
        result (rw/rewrite-file->patch file spec)]
    (testing "the skipped form produces no hit and no op"
      (is (not (contains? (hits-of result) "fixture.emacs/*eval-fn*"))))
    (testing "and it is reported as skipped, with what it would have replaced"
      (is (contains? (skipped-of result) "fixture.emacs/*eval-fn*"))
      (is (= 1 (:would-have-replaced (first (filter #(= "fixture.emacs/*eval-fn*" (:qn %))
                                                    (:skipped result)))))))
    (testing "an unskipped form in the same file is still rewritten"
      (is (contains? (hits-of result) "fixture.emacs/caller")))
    (testing "the file on disk is untouched: planning writes nothing"
      (is (= eval-fn-source (slurp file))))))

(deftest the_skipped_form_text_is_byte_identical_in_the_planned_patch
  (let [file (temp-file! eval-fn-source)
        spec {:where {:pattern '(old-eval ?code)}
              :to '(replacement ?code)
              :skip-qns ["fixture.emacs/*eval-fn*"]}
        result (rw/rewrite-file->patch file spec)
        bodies (->> (:patch result) :ops (map :new-body) (remove nil?) (apply str))]
    (testing "no planned op carries the skipped form's new body"
      (is (not (re-find #"\*eval-fn\*" (str bodies)))))))

;; ------------------------------------------------------------- the skip set

(deftest skip-qns-accepts-strings-and-symbols
  (is (= #{"a/b"} (rw/skip-set {:skip-qns ["a/b"]})))
  (is (= #{"a/b"} (rw/skip-set {:skip-qns ['a/b]})))
  (is (= #{} (rw/skip-set {})))
  (is (= #{} (rw/skip-set {:skip-qns []})))
  (testing "a nil member cannot become the qn of a nameless form"
    (is (= #{"a/b"} (rw/skip-set {:skip-qns ["a/b" nil]})))
    (is (false? (rw/skipped-qn? {:skip-qns [nil]} nil)))))

;; -------------------------------------------------------- self-reference

(deftest a-template-naming-its-own-target-is-self-referencing
  (testing "the exact card shape: :to calls the var being defined"
    (is (true? (rw/self-referencing? "fixture.emacs/*eval-fn*" '(*eval-fn* ?code))))
    (is (true? (rw/self-referencing? "fixture.emacs/*eval-fn*"
                                     '(fn ([code] (fixture.emacs/*eval-fn* code)))))))
  (testing "an unrelated template is not"
    (is (false? (rw/self-referencing? "fixture.emacs/*eval-fn*" '(other-fn ?code))))
    (is (false? (rw/self-referencing? "fixture.emacs/caller" '(*eval-fn* ?code)))))
  (testing "nameless forms and empty templates never trip the guard"
    (is (false? (rw/self-referencing? nil '(*eval-fn* ?code))))
    (is (false? (rw/self-referencing? "a/b" nil)))))

(deftest a-self-referencing-rewrite-is-refused-not-applied
  (let [file (temp-file! eval-fn-source)
        spec {:where {:pattern '(old-eval ?code)}
              :to '(*eval-fn* ?code)}
        result (rw/rewrite-file->patch file spec)]
    (testing "the offending form is refused with a named reason"
      (is (= [{:qn "fixture.emacs/*eval-fn*" :reason :rewrite/self-reference}]
             (:refused result))))
    (testing "and never counted as a hit"
      (is (not (contains? (hits-of result) "fixture.emacs/*eval-fn*"))))
    (testing "the file is untouched"
      (is (= eval-fn-source (slurp file))))))

;; --------------------------------------------------------------- verdicts

(deftest the-verdict-is-decided-in-one-place
  (let [spec {:to '(*eval-fn* ?code) :skip-qns ["a/skipped"]}]
    (is (= :skip (rw/form-guard-verdict spec "a/skipped")))
    (is (= :refuse/self-reference (rw/form-guard-verdict spec "x/*eval-fn*")))
    (is (= :rewrite (rw/form-guard-verdict spec "x/ordinary")))
    (testing "skip wins over refuse: an excluded form is not even examined"
      (is (= :skip (rw/form-guard-verdict {:to '(*eval-fn* ?code)
                                           :skip-qns ["x/*eval-fn*"]}
                                          "x/*eval-fn*"))))))
