;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.detectors.body-dup-test
  "The cross-scope duplicate detector: what normalisation ignores, what it
   keeps apart, and the summary row it answers, over throwaway repositories."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-carto.cartography.detectors.body-dup :as dup]
            [hive-carto.cartography.handlers.detectors :as h]))

(def ^:private body
  "(defn %s
  \"%s\"
  [sym]
  ;; resolve softly
  (try (requiring-resolve sym)
       (catch Throwable _ nil)))")

(deftest normalise-ignores-name-docstring-comments-and-layout
  (is (= (dup/normalise (format body "try-resolve" "One doc."))
         (dup/normalise (str/replace (format body "soft-resolve" "Other doc.") "(defn " "(defn- "))
         "(defn _ [sym] (try (requiring-resolve sym) (catch Throwable _ nil)))"))
  (testing "undesired: a changed token sharing the cluster"
    (is (not= (dup/normalise "(defn f [x] (inc x))") (dup/normalise "(defn f [x] (dec x))"))))
  (testing "undesired: an unreadable form throwing"
    (is (nil? (dup/normalise "(defn f [x")))))

(deftest clusters-need-two-members-and-the-minimum-size
  (let [d (fn [qn scope src] {:qn qn :file (str "/" scope "/a.clj") :line 1 :scope scope :source src})
        long-a (format body "a" "x")
        long-b (format body "b" "y")
        short  "(defn s [x] x)"
        cs     (dup/clusters [(d "p/a" "p" long-a) (d "q/b" "q" long-b)
                              (d "p/s" "p" short) (d "q/s" "q" short)
                              (d "p/lone" "p" "(defn lone [x]\n (+ x 1)\n (+ x 2)\n (+ x 3)\n (+ x 4))")]
                             5)]
    (is (= 1 (count cs)) "the short pair is under min-loc; the lone defn has no twin")
    (is (= ["p/a" "q/b"] (mapv :qn (:members (first cs)))))
    (is (= 2 (count (dup/clusters [(d "p/s" "p" short) (d "q/s" "q" short)
                                   (d "p/a" "p" long-a) (d "q/b" "q" long-b)]
                                  1))))))

(deftest a-cluster-row-is-a-summary
  (let [ms  (mapv (fn [i] {:qn (str "n" i "/f") :file (str "/r/n" i ".clj") :line i
                           :scope (if (even? i) "r1" "r2")})
                  (range 12))
        row (dup/cluster->row {:key "k" :loc 6 :members ms} 10)]
    (is (= 12 (:count row)))
    (is (= 10 (count (:members row))))
    (is (= 2 (:more row)))
    (is (= ["r1" "r2"] (:scopes row)))
    (is (= "n0/f /r/n0.clj:0" (first (:members row))))
    (is (= 66.0 (:score row)) "11 extra copies of 6 lines")
    (is (not-any? #(contains? row %) [:source :body]))))

(defn- repo! [root files]
  (doseq [[rel src] files]
    (let [f (io/file root rel)] (io/make-parents f) (spit f src)))
  (.getPath (io/file root)))

(deftest run-fn-clusters-across-scopes-and-skips-copies
  (let [tmp (.toFile (java.nio.file.Files/createTempDirectory
                      "body-dup" (make-array java.nio.file.attribute.FileAttribute 0)))
        r1  (repo! (io/file tmp "r1")
                   {"src/a/util.clj"           (str "(ns a.util)\n" (format body "try-resolve" "d"))
                    ".worktrees/x/src/a/u.clj" (str "(ns a.u)\n" (format body "copy" "d"))
                    "test/a/util_test.clj"     (str "(ns a.util-test)\n" (format body "t" "d"))})
        r2  (repo! (io/file tmp "r2")
                   {"src/b/res.clj" (str "(ns b.res)\n" (format body "soft-resolve" "e"))})]
    (testing "desired: one cluster spanning both scopes, worktree copy never read"
      (let [rows (dup/run-fn {:scopes [r1 r2] :exclude-tests "true"})]
        (is (= 1 (count rows)))
        (is (= [r1 r2] (:scopes (first rows))))
        (is (= 2 (:count (first rows))))))
    (testing "desired: test code joins unless excluded"
      (is (= 3 (:count (first (dup/run-fn {:scopes [r1 r2]}))))))
    (testing "desired: the handler keeps rows from every scope"
      (let [out (json/read-str (:text (h/handle-carto-detect
                                       {:detector "body-dup" :scope r1 :scopes [r1 r2]
                                        :exclude-tests true}))
                               :key-fn keyword)]
        (is (= 1 (:total out)))
        (is (= 2 (:count (first (:results out)))))))
    (testing "undesired: min-loc above every body still clustering"
      (is (empty? (dup/run-fn {:scopes [r1 r2] :min-loc "50"}))))))
