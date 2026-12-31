;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.artisan.action-algebra.diff-preview-trifecta-test
  "action_plan derives a bounded before/after source diff from the lowered
   CartoPatch and the plan-time ctx :source. Pure: no IO, no stubs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.artisan.action-algebra.diff-preview :as dp]
            [hive-carto.artisan.carto.kernel.patch :as patch]))

(def ^:private ctx
  {:source  {"a.b/foo" "(defn foo []\n  (io!)\n  1)"}
   :file-of {"a.b/foo" "src/a/b.clj"}})

(def ^:private replace-patch
  (patch/carto-patch :patch/replace-form
                     {:qn "a.b/foo" :new-body "(defn foo [x]\n  x)"}))

(defn diff-for
  "Subject: the derived diff of the fixed replace patch at one verbosity."
  [verbosity]
  (dp/derived-diff replace-patch ctx verbosity))

(deftrifecta derived-diff-verbosity
  diff-for
  {:golden-path "test/golden/action-algebra/diff-preview.edn"
   :cases {:summary "summary" :diff "diff" :full "full" :unknown "bogus" :absent nil}
   :gen (gen/elements ["summary" "diff" "full" "bogus" nil])
   :pred (fn [out]
           (or (nil? out)
               (and (str/includes? (:diff out) "-  (io!)")
                    (str/includes? (:diff out) "+(defn foo [x]")
                    (str/includes? (:diff out) "--- a/src/a/b.clj")
                    (= 1 (:forms out))
                    (false? (:truncated? out)))))
   :num-tests 30
   :mutations [["swap-before-after"
                (fn [verbosity]
                  (let [out (dp/derived-diff
                             replace-patch
                             {:source {"a.b/foo" "(defn foo [x]\n  x)"}
                              :file-of {"a.b/foo" "src/a/b.clj"}}
                             verbosity)]
                    (when out
                      (assoc out :diff
                             (str/replace (:diff out) "-(defn foo [x]" "+(defn foo [x]")))))]]})

(deftest summary-carries-no-diff
  (is (nil? (diff-for "summary"))))

(deftest diff-is-bounded-and-says-what-it-cut
  (testing "a rewrite larger than the knob's bound is cut with a count"
    (let [big   (str/join "\n" (map #(str "  (step-" % ")") (range 600)))
          p     (patch/carto-patch :patch/replace-form
                                   {:qn "a.b/foo"
                                    :new-body (str "(defn foo []\n" big ")")})
          out   (dp/derived-diff p ctx "diff")]
      (is (true? (:truncated? out)))
      (is (str/includes? (:diff out) "diff truncated,"))
      (is (< (count (:diff out)) (+ 4200 (count "\n... diff truncated, 99999 more chars"))))
      (is (false? (:truncated? (dp/derived-diff p ctx "full")))
          "the full knob rides the file-diff ceiling"))))

(deftest ops-without-a-form-body-yield-no-diff
  (is (nil? (dp/derived-diff
             (patch/carto-patch :patch/add-require
                                {:file "src/a/b.clj" :ns "x.y" :as "y"})
             ctx "diff"))))

(deftest move-patch-shows-removal-and-insertion
  (let [p   (patch/concat-patch
             (patch/carto-patch :patch/delete-form {:qn "a.b/foo"})
             (patch/carto-patch :patch/insert-form
                                {:file "src/a/dest.clj" :body "(defn foo [] 1)" :after nil}))
        out (dp/derived-diff p ctx "diff")]
    (is (= 2 (:forms out)))
    (is (str/includes? (:diff out) "--- a/src/a/b.clj"))
    (is (str/includes? (:diff out) "+++ b/src/a/dest.clj"))))
