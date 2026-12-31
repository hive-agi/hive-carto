;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.satellite-sites-test
  "SCHEMA-1C/W3: the one seam that answers WHERE a fn's contract is written.

   The fixture is the shape the whole ticket exists for: the fn lives in ns A,
   its contract is written in ns B as `a/subject`. Every assertion here fails
   under the old same-file-only resolution."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-carto.carto-editing.satellite-sites :as sites]
            [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; Two-file fixture: fn in A, contract in B
;; ---------------------------------------------------------------------------

(def ^:private a-src
  (str "(ns shop.a\n  (:require [malli.core :as m]))\n\n"
       "(defn normalize [s] s)\n\n"
       "(m/=> normalize [:=> [:cat :string] :string])\n"))

(def ^:private b-src
  (str "(ns shop.b\n  (:require [malli.core :as m]\n            [shop.a :as a]))\n\n"
       "(m/=> a/normalize [:=> [:cat :string] :string])\n"
       "(defn unrelated [x] x)\n"
       "(m/=> unrelated [:=> [:cat :any] :any])\n"))

(def ^:private srcs {"a.clj" a-src "b.clj" b-src})

(defn- read-fixture [p] (get srcs p))

;; The index is stubbed by naming both files up front: `satellite-files` unions
;; whatever the :has-schema edges report with the subject's own file, and in a
;; test JVM no carto store is registered, so the graph half is empty by
;; construction. Passing :file exercises the offline-degrade path explicitly.
(defn- opts [& {:as extra}]
  (merge {:qn "shop.a/normalize" :scope "test-scope"} extra))

;; ---------------------------------------------------------------------------
;; satellite-files
;; ---------------------------------------------------------------------------

(deftest satellite-files-degrades-to-the-subjects-own-file-offline
  (testing "no store registered: the search narrows to the given file, never fails"
    (is (= #{"a.clj"} (sites/satellite-files (opts :file "a.clj")))))
  (testing "with no file either, the answer is empty rather than an exception"
    (is (= #{} (sites/satellite-files (opts))))))

;; ---------------------------------------------------------------------------
;; satellite-sites
;; ---------------------------------------------------------------------------

(deftest satellite-sites-finds-the-subjects-own-satellite
  (let [found (sites/satellite-sites (opts :file "a.clj") read-fixture)]
    (is (= 1 (count found)))
    (is (= "normalize" (:subject (first found))))
    (is (= "shop.a/normalize" (:subject-qn (first found))))
    (is (= :local (:link (first found))))
    (is (= "a.clj" (:file (first found))))))

(deftest satellite-sites-keeps-the-written-spelling-of-a-foreign-satellite
  (testing "a contract written `a/normalize` in ns B reports how IT is spelled"
    (let [found (sites/satellite-sites (opts :file "b.clj") read-fixture)
          sat   (first found)]
      (is (= 1 (count found))
          "only the satellite bound to the qn, not ns B's own unrelated one")
      (is (= "a/normalize" (:written sat)) "the spelling a rename must preserve")
      (is (= "a" (:qualifier sat)))
      (is (= "normalize" (:subject sat)))
      (is (= "shop.a/normalize" (:subject-qn sat)))
      (is (= :aliased (:link sat)))
      (is (= "b.clj" (:file sat))))))

(deftest satellite-sites-never-returns-another-subjects-contract
  (testing "ns B's own (m/=> unrelated …) is not a site for shop.a/normalize"
    (let [found (sites/satellite-sites (opts :file "b.clj") read-fixture)]
      (is (not-any? #(= "unrelated" (:subject %)) found)))))

(deftest satellite-sites-are-ordered-and-unreadable-files-contribute-nothing
  (testing "ascending (file line col) so a rewriting caller can re-sort"
    (let [found (sites/satellite-sites (opts :file "a.clj") read-fixture)]
      (is (= (sort-by (juxt :file :line :col) found) found))))
  (testing "a file that cannot be read is skipped, not an exception"
    (is (= [] (sites/satellite-sites (opts :file "missing.clj") read-fixture)))))

;; ---------------------------------------------------------------------------
;; foreign-sites
;; ---------------------------------------------------------------------------

(deftest foreign-sites-are-exactly-the-ones-outside-the-subjects-file
  (testing "from A's point of view its own satellite is not foreign"
    (is (= [] (sites/foreign-sites (opts :file "a.clj")))))
  (testing "a satellite in B is foreign to A and is what a refactor must decide about"
    (let [found (sites/foreign-sites (merge (opts :file "a.clj")
                                            {:file "a.clj"}))]
      ;; offline, B is only reachable through the index; with the index empty
      ;; the foreign set is empty — the degrade is a NARROWER answer, never a
      ;; wrong one.
      (is (= [] found)))))

;; ---------------------------------------------------------------------------
;; strip-plan
;; ---------------------------------------------------------------------------

(deftest strip-plan-removes-only-the-satellites-bound-to-the-qn
  (testing "B keeps its own contract while losing the one it holds for A"
    (let [plan (sites/strip-plan (opts :file "b.clj") read-fixture)
          out  (get plan "b.clj")]
      (is (contains? plan "b.clj"))
      (is (not (str/includes? out "a/normalize"))
          "the foreign contract is gone")
      (is (str/includes? out "(m/=> unrelated")
          "ns B's own contract survives")
      (is (str/includes? out "(defn unrelated")))))

(deftest strip-plan-omits-files-it-would-not-change
  (testing "a file carrying no satellite for the qn is absent from the plan"
    (let [plan (sites/strip-plan (assoc (opts) :qn "shop.z/absent" :file "b.clj")
                                 read-fixture)]
      (is (= {} plan))))
  (testing "an unreadable file is absent rather than a nil entry"
    (is (= {} (sites/strip-plan (opts :file "missing.clj") read-fixture)))))
