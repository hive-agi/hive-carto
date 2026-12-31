;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.file-diff-test
  "The unified diff a transaction's facts carry: correct on the four file
   changes, bounded, and an edit script that reconstructs both sides."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.carto-editing.file-diff :as fd]))

(deftest a-modified-file-diffs-as-one-hunk-with-context
  (let [before "(ns a)\n\n(defn alpha [] 1)\n\n(defn beta [] 2)\n"
        after "(ns a)\n\n(defn alpha [] 10)\n\n(defn beta [] 2)\n"
        diff (fd/unified-diff "src/a.clj" before after)]
    (is (= ["--- a/src/a.clj"
            "+++ b/src/a.clj"
            "@@ -1,5 +1,5 @@"
            " (ns a)"
            " "
            "-(defn alpha [] 1)"
            "+(defn alpha [] 10)"
            " "
            " (defn beta [] 2)"]
           (str/split-lines diff)))))

(deftest a-created-and-a-deleted-file-name-dev-null
  (testing "created"
    (is (= ["--- /dev/null" "+++ b/n.clj" "@@ -0,0 +1,1 @@" "+(ns n)"]
           (str/split-lines (fd/unified-diff "n.clj" nil "(ns n)\n")))))
  (testing "deleted"
    (is (= ["--- a/n.clj" "+++ /dev/null" "@@ -1,1 +0,0 @@" "-(ns n)"]
           (str/split-lines (fd/unified-diff "n.clj" "(ns n)\n" nil)))))
  (testing "unchanged"
    (is (nil? (fd/unified-diff "n.clj" "(ns n)\n" "(ns n)\n")))))

(deftest an-absolute-path-sits-under-the-prefix-without-a-double-slash
  (is (= ["--- a/tmp/x/f.clj" "+++ b/tmp/x/f.clj"]
         (take 2 (str/split-lines (fd/unified-diff "/tmp/x/f.clj" "a\n" "b\n"))))))

(deftest distant-changes-become-separate-hunks
  (let [before (str/join "\n" (map #(str "line " %) (range 1 31)))
        after (-> before
                  (str/replace "line 2\n" "line two\n")
                  (str/replace "line 28\n" "line twenty-eight\n"))
        diff (fd/unified-diff "f" before after)]
    (is (= 2 (count (re-seq #"(?m)^@@" diff))))
    (is (str/includes? diff "@@ -1,5 +1,5 @@"))
    (testing "the last hunk is clipped at the end of the file"
      (is (str/includes? diff "@@ -25,6 +25,6 @@")))))

(deftest file-change-is-the-closed-verdict-on-two-images
  (is (= :create (fd/file-change nil "x")))
  (is (= :delete (fd/file-change "x" nil)))
  (is (= :modify (fd/file-change "x" "y")))
  (is (nil? (fd/file-change "x" "x")))
  (is (nil? (fd/file-change nil nil))))

(deftest a-transaction-diff-covers-every-changed-file-in-path-order-and-skips-the-unchanged
  (let [pre {"b.clj" "(ns b)\n"
             "a.clj" :absent
             "c.clj" "(ns c)\n"
             "d.clj" "(ns d)\n"}
        now {"b.clj" "(ns b)\n(def x 1)\n"
             "a.clj" "(ns a)\n"
             "c.clj" "(ns c)\n"}
        {:keys [diff diff-truncated? file-deltas]} (fd/transaction-diff pre #(get now %))]
    (is (= [{:path "a.clj" :change :create}
            {:path "b.clj" :change :modify}
            {:path "d.clj" :change :delete}]
           file-deltas))
    (is (false? diff-truncated?))
    (is (= ["--- /dev/null" "--- a/b.clj" "--- a/d.clj"]
           (filter #(str/starts-with? % "---") (str/split-lines diff))))
    (is (nil? (fd/transaction-diff {"c.clj" "(ns c)\n"} #(get now %)))
        "nothing changed, nothing to say")))

(deftest the-diff-text-is-bounded-and-says-what-it-cut
  (let [big (str/join "\n" (map #(str "line " %) (range 20000)))
        {:keys [diff diff-truncated?]} (fd/transaction-diff {"f" :absent} (constantly big))]
    (is (true? diff-truncated?))
    (is (<= (count diff) (+ fd/max-diff-chars 64)))
    (is (re-find #"diff truncated, \d+ more chars$" diff))))

(deftest a-middle-too-large-to-align-is-one-replacement-hunk
  (let [before (str/join "\n" (map #(str "old " %) (range 2000)))
        after (str/join "\n" (map #(str "new " %) (range 2000)))
        diff (fd/unified-diff "f" before after)]
    (is (= 1 (count (re-seq #"(?m)^@@" diff))))
    (is (str/includes? diff "@@ -1,2000 +1,2000 @@"))))

(defn- side
  [script keep]
  (->> script (filter (comp keep first)) (map second)))

(defspec the-edit-script-reconstructs-both-sides 200
  (prop/for-all [a (gen/vector (gen/elements ["x" "y" "z" "w"]) 0 12)
                 b (gen/vector (gen/elements ["x" "y" "z" "w"]) 0 12)]
    (let [before (str/join "\n" a)
          after (str/join "\n" b)
          script (fd/edit-script before after)]
      (and (= a (vec (side script #{:= :-})))
           (= b (vec (side script #{:= :+})))))))
