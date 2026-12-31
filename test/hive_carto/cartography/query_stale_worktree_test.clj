;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.query-stale-worktree-test
  "`query-stale` on a linked worktree scope compares each worktree file with
   the parent row it inherits, by content hash, at the worktree's own path."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-carto.cartography.baseline :as baseline]
            [hive-carto.cartography.query :as query]
            [hive-carto.cartography.scan :as scan]
            [hive-carto.cartography.worktree.inherited-hashes :as ih]))

(def ^:dynamic *root* nil)

(defn- rm-rf! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [c (.listFiles f)] (rm-rf! c)))
  (.delete f))

(use-fixtures :each
  (fn [t]
    (let [d (.toFile (java.nio.file.Files/createTempDirectory
                      "carto-wt-stale" (into-array java.nio.file.attribute.FileAttribute [])))]
      (try (binding [*root* (.getCanonicalPath d)] (t))
           (finally (rm-rf! d))))))

(defn- put! [dir rel content]
  (let [f (io/file *root* dir rel)]
    (io/make-parents f)
    (spit f content)
    (.getPath f)))

(defn- fixture
  "main/ holds a, b, d; the worktree holds a (same), b (edited), c (new) and
   no d. The parent index holds rows for main's a, b, d."
  []
  (let [main (str *root* "/main")
        wt   (str *root* "/wt")
        m-a  (put! "main" "src/a.clj" "(ns a)")
        m-b  (put! "main" "src/b.clj" "(ns b)")
        m-d  (put! "main" "src/d.clj" "(ns d)")
        w-a  (put! "wt" "src/a.clj" "(ns a)")
        w-b  (put! "wt" "src/b.clj" "(ns b)\n(def edited 1)")
        w-c  (put! "wt" "src/c.clj" "(ns c)")]
    {:main main :wt wt :w-a w-a :w-b w-b :w-c w-c
     :parent-rows {m-a (scan/file-content-hash m-a)
                   m-b (scan/file-content-hash m-b)
                   m-d (scan/file-content-hash m-d)}}))

(defn- stale-of [{:keys [main wt w-a w-b w-c]} rows]
  (query/query-stale {:scope            wt
                      :stored-hashes-fn (constantly rows)
                      :worktree-fn      (fn [_] {:main-dir main :worktree-dir wt})
                      :walk-fn          (fn [_ _] #{w-a w-b w-c})}))

(deftest an-untouched-worktree-file-is-fresh-through-its-parent-row
  (let [{:keys [w-a w-b w-c parent-rows] :as fx} (fixture)
        r (stale-of fx parent-rows)]
    (testing "only what the worktree changed or added is stale"
      (is (= #{{:file w-b :change :modified} {:file w-c :change :added}}
             (set (:stale-files r))))
      (is (not-any? #(= w-a (:file %)) (:stale-files r))))
    (testing "the inherited rows count as tracked, and are not the worktree's own"
      (is (= 3 (:total-tracked r)))
      (is (= {} (:stored-hashes r))))
    (testing "auto routes the worktree to an incremental sync of the delta"
      (is (= {:strategy :warm-stale :stale 2}
             (select-keys (baseline/classify r) [:strategy :stale]))))))

(deftest a-worktree-row-outranks-the-parent-row-it-shadows
  (let [{:keys [w-b w-c parent-rows] :as fx} (fixture)
        own {w-b (scan/file-content-hash w-b)
             w-c (scan/file-content-hash w-c)}
        r   (stale-of fx (merge parent-rows own))]
    (is (= [] (:stale-files r)))
    (is (= own (:stored-hashes r)))
    (is (= :warm-fresh (:strategy (baseline/classify r))))))

(deftest a-scope-that-is-not-a-worktree-keeps-every-row
  (let [{:keys [w-a w-b w-c]} (fixture)
        rows {w-a (scan/file-content-hash w-a)}
        r    (query/query-stale {:scope            (str *root* "/wt")
                                 :stored-hashes-fn (constantly rows)
                                 :worktree-fn      (constantly nil)
                                 :walk-fn          (fn [_ _] #{w-a w-b w-c})})]
    (is (= rows (:stored-hashes r)))
    (is (= #{w-b w-c} (set (map :file (:stale-files r)))))))

(deftest inherit-hashes-rebases-parent-rows-and-lets-own-rows-win
  (is (= {:own       {"/w/src/b.clj" "own-b" "/elsewhere/x.clj" "x"}
          :inherited {"/w/src/a.clj" "pa"}}
         (ih/inherit-hashes "/m" "/w" {"/m/src/a.clj"     "pa"
                                       "/m/src/b.clj"     "pb"
                                       "/w/src/b.clj"     "own-b"
                                       "/elsewhere/x.clj" "x"}))))

(deftest a-worktree-nested-under-its-main-checkout-is-not-inherited
  (is (= {:own {"/m/.wt/x/a.clj" "w"} :inherited {"/m/.wt/x/b.clj" "pb"}}
         (ih/inherit-hashes "/m" "/m/.wt/x" {"/m/.wt/x/a.clj" "w"
                                             "/m/b.clj"       "pb"}))))

(deftest split-without-a-worktree-owns-everything
  (is (= {:own {"/a" "1"} :inherited {}} (ih/split (constantly nil) "/d" {"/a" "1"})))
  (is (= {:own {"/a" "1"} :inherited {}} (ih/split (fn [_] (throw (ex-info "unreached" {}))) nil {"/a" "1"}))))

(deftest inherited-stale-reports-only-differing-present-files
  (is (= [{:file "/w/b" :change :modified}]
         (ih/inherited-stale {"/w/a" "1" "/w/b" "changed"}
                             {"/w/a" "1" "/w/b" "2" "/w/gone" "3"}))))
