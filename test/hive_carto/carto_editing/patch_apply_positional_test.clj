;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.patch-apply-positional-test
  "Keystone: replace/delete a NAMELESS top-level form by file+line.

   Enables schema-aware rename/extract, whose (m/=> subj …) satellites
   have no def-name. Isolated — every test writes an ephemeral tmp file
   and never touches a live scope (apply-patch! runs sans :scope, so no
   KG verify-isomorphism)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [hive-carto.artisan.carto.kernel.target :as tgt]
            [hive-carto.carto-editing.patch-apply :as pa]
            [hive-shape.fs.ops :as fo]))

(def ^:private sample
  (str "(ns t)\n\n"
       "(defn foo [x] (inc x))\n\n"
       "(m/=> foo [:=> [:cat :int] :int])\n"))

(defn- tmp! [content]
  (let [f (doto (java.io.File/createTempFile "positional-" ".clj") .deleteOnExit)]
    (spit f content)
    (.getAbsolutePath f)))

;; ---------------------------------------------------------------------------
;; file-ops primitives — positional (nameless) mode
;; ---------------------------------------------------------------------------

(deftest delete-form-file-positional-no-qn
  (testing "blank qn + :target-line deletes the top-level form at that line"
    (let [file (tmp! sample)
          r    (fo/delete-form-file {:file file :target-line 5})]
      (is (not (:error r)) (pr-str r))
      (is (= "(m/=> foo [:=> [:cat :int] :int])" (str/trim (:deleted-source r))))
      (let [out (slurp file)]
        (is (str/includes? out "(defn foo") "sibling defn untouched")
        (is (not (str/includes? out "m/=>")) "schema form gone")))))

(deftest write-form-file-positional-no-qn
  (testing "blank qn + :target-line replaces the whole form at that line"
    (let [file (tmp! sample)
          r    (fo/write-form-file {:file file :target-line 5
                                    :new-body "(m/=> bar [:=> [:cat :int] :int])"})]
      (is (not (:error r)) (pr-str r))
      (let [out (slurp file)]
        (is (str/includes? out "(m/=> bar") "schema subject rewritten")
        (is (not (str/includes? out "=> foo")) "old schema replaced")
        (is (str/includes? out "(defn foo") "sibling defn untouched")))))

;; ---------------------------------------------------------------------------
;; execute-op! — patch ops carrying a file-position target (no qn)
;; ---------------------------------------------------------------------------

(deftest execute-replace-form-by-position
  (testing ":patch/replace-form with file-position target (no qn) replaces nameless form"
    (let [file (tmp! sample)
          op   (patch/carto-patch
                :patch/replace-form
                {:new-body "(m/=> bar [:=> [:cat :int] :int])"
                 :target   (tgt/file-position-target {:file file :line 5})})
          r    (pa/execute-op! op)]
      (is (:ok r) (pr-str r))
      (is (str/includes? (slurp file) "(m/=> bar")))))

(deftest execute-delete-form-by-position
  (testing ":patch/delete-form with file-position target (no qn) deletes nameless form"
    (let [file (tmp! sample)
          op   (patch/carto-patch
                :patch/delete-form
                {:target (tgt/file-position-target {:file file :line 5})})
          r    (pa/execute-op! op)]
      (is (:ok r) (pr-str r))
      (is (not (str/includes? (slurp file) "m/=>")))
      (is (str/includes? (slurp file) "(defn foo")))))

;; ---------------------------------------------------------------------------
;; apply-patch! — end-to-end transactional, with rollback
;; ---------------------------------------------------------------------------

(deftest apply-patch-positional-replace-persists
  (testing "apply-patch! commits a nameless-form replace to disk"
    (let [file  (tmp! sample)
          patch (patch/carto-patch
                 :patch/replace-form
                 {:new-body "(m/=> bar [:=> [:cat :int] :int])"
                  :target   (tgt/file-position-target {:file file :line 5})})
          r     (pa/apply-patch! patch {})]
      (is (not (= :rollback (:error r))) (pr-str r))
      (is (str/includes? (slurp file) "(m/=> bar")))))

(deftest positional-still-honors-existing-qn-path
  (testing "regression: qn-addressed replace still works (additive change)"
    (let [file (tmp! sample)
          op   (patch/carto-patch :patch/replace-form
                                  {:qn "t/foo" :file file
                                   :new-body "(defn foo [x] (dec x))"})
          r    (pa/execute-op! op)]
      (is (:ok r) (pr-str r))
      (is (str/includes? (slurp file) "(dec x)")))))

(deftest transaction-refuses-a-position-shifted-by-an-earlier-op
  (testing "a later coordinate is rejected before the earlier insert touches disk"
    (let [before (str "(ns t)\n\n"
                      "(def a 1)\n\n"
                      "(def b 2)\n")
          file   (tmp! before)
          tx     (patch/concat-patch
                  (patch/carto-patch :patch/insert-form
                                     {:file file :body "(def inserted 9)" :after "a"})
                  (patch/carto-patch
                   :patch/replace-form
                   {:new-body "(def b 3)"
                    :target   (tgt/file-position-target {:file file :line 5})}))
          result (pa/apply-patch! tx {})]
      (is (= :stale-position-target (:error result)) (pr-str result))
      (is (= 1 (:op-index result)))
      (is (= 0 (:previous-op-index result)))
      (is (= before (slurp file)) "refusal must happen before every write"))))

(deftest positional-first-then-anchored-edit-remains-valid
  (testing "callers can make coordinate intent stable by putting it first"
    (let [file (tmp! (str "(ns t)\n\n"
                          "(def a 1)\n\n"
                          "(def b 2)\n"))
          tx   (patch/concat-patch
                (patch/carto-patch
                 :patch/replace-form
                 {:new-body "(def b 3)"
                  :target   (tgt/file-position-target {:file file :line 5})})
                (patch/carto-patch :patch/insert-form
                                   {:file file :body "(def inserted 9)" :after "a"}))
          result (pa/apply-patch! tx {})
          after  (slurp file)]
      (is (:ok result) (pr-str result))
      (is (str/includes? after "(def inserted 9)"))
      (is (str/includes? after "(def b 3)"))
      (is (not (str/includes? after "(def b 2)"))))))

(deftest same-span-qn-replace-does-not-stale-a-later-position
  (testing "renames/caller rewrites may safely precede a schema satellite"
    (let [file (tmp! (str "(ns t)\n\n"
                          "(def a 1)\n\n"
                          "(def b 2)\n"))
          tx   (patch/concat-patch
                (patch/carto-patch :patch/replace-form
                                   {:qn "t/a" :file file :new-body "(def a 7)"})
                (patch/carto-patch
                 :patch/replace-form
                 {:new-body "(def b 3)"
                  :target   (tgt/file-position-target {:file file :line 5})}))
          result (pa/apply-patch! tx {})
          after  (slurp file)]
      (is (:ok result) (pr-str result))
      (is (str/includes? after "(def a 7)"))
      (is (str/includes? after "(def b 3)")))))

(deftest last-form-edits-preserve-the-eof-newline-state
  (doseq [[source written deleted]
          [["(ns t)\n\n(def b 1)\n" "(ns t)\n\n(def b 2)\n" "(ns t)\n"]
           ["(ns t)\n\n(def b 1)"   "(ns t)\n\n(def b 2)"   "(ns t)"]]]
    (testing (str "source " (pr-str source))
      (let [file (tmp! source)]
        (is (:ok (fo/write-form-file
                  {:file file :qn "t/b" :new-body "(def b 2)"})))
        (is (= written (slurp file)))
        (spit file source)
        (is (:ok (fo/delete-form-file {:file file :qn "t/b"})))
        (is (= deleted (slurp file)))))))
