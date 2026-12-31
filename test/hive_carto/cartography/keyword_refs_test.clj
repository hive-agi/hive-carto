;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.keyword-refs-test
  "Coverage for the pure keyword-literal reference core
   `hive-carto.cartography.keyword-refs`.

   The fixture is shaped like clj-kondo's `:keywords` analysis, which already
   resolves `::kw` to the current ns and `::alias/kw` through the ns form, and
   never reports text inside strings or comments. The invariants:

   - a qualified target matches a keyword IFF resolved ns and name are equal,
     however it was spelled (`:a/b`, `::b` inside ns a, `::alias/b`);
   - a bare `:name` target matches only UNQUALIFIED keywords;
   - an auto-resolved keyword whose alias kondo could not resolve is never a
     match, but is reported separately when its name agrees;
   - the enclosing def is `from/from-var`, and a keyword outside any def is
     :top-level? with the ns as its qn."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [hive-carto.cartography.keyword-refs :as kw]))

(deftest keyword-target?-recognises-keyword-spellings
  (is (kw/keyword-target? ":block/frontier"))
  (is (kw/keyword-target? ":frontier"))
  (is (kw/keyword-target? "::frontier"))
  (is (not (kw/keyword-target? "block/frontier")))
  (is (not (kw/keyword-target? ":")))
  (is (not (kw/keyword-target? nil))))

(deftest parse-keyword-target-keeps-the-keyword
  (testing "qualified"
    (is (= {:ns "block" :name "frontier" :auto-resolved? false}
           (kw/parse-keyword-target ":block/frontier"))))
  (testing "unqualified"
    (is (= {:ns nil :name "frontier" :auto-resolved? false}
           (kw/parse-keyword-target ":frontier"))))
  (testing "dotted ns keeps every segment"
    (is (= {:ns "hive.ext" :name "register!" :auto-resolved? false}
           (kw/parse-keyword-target ":hive.ext/register!"))))
  (testing "auto-resolved spelling is flagged, it needs a namespace to mean anything"
    (is (true? (:auto-resolved? (kw/parse-keyword-target "::frontier"))))))

(def ^:private fixture
  "clj-kondo `:keywords` rows for one file in ns demo.core that requires
   other.ns :as o. Strings and comments never produce rows, so none appear."
  [{:filename "/p/demo.clj" :row 2 :col 9 :ns 'block :name "frontier"
    :from 'demo.core :from-var 'k1}
   {:filename "/p/demo.clj" :row 3 :col 21 :ns 'block :name "frontier"
    :from 'demo.core :from-var 'f}
   {:filename "/p/demo.clj" :row 5 :col 9 :ns 'block :name "frontier"
    :from 'demo.core}
   {:filename "/p/demo.clj" :row 3 :col 71 :ns 'demo.core :name "local"
    :auto-resolved true :from 'demo.core :from-var 'f}
   {:filename "/p/demo.clj" :row 3 :col 79 :ns 'other.ns :name "aliased"
    :auto-resolved true :alias 'o :from 'demo.core :from-var 'f}
   {:filename "/p/demo.clj" :row 3 :col 91 :ns :clj-kondo/unknown-namespace
    :name "aliased" :auto-resolved true :from 'demo.core :from-var 'f}
   {:filename "/p/demo.clj" :row 6 :col 38 :name "frontier" :from 'demo.core}
   {:filename "/p/other.clj" :row 1 :col 1 :ns 'other :name "frontier"
    :from 'other.core :from-var 'g}])

(deftest qualified-target-matches-resolved-ns-and-name
  (let [{:keys [references unresolved]}
        (kw/keyword-report fixture (kw/parse-keyword-target ":block/frontier"))]
    (testing "three :block/frontier literals, not :other/frontier, not bare :frontier"
      (is (= 3 (count references)))
      (is (every? #(= ":block/frontier" (:keyword %)) references)))
    (testing "sorted by file, line, col"
      (is (= [2 3 5] (map :line references))))
    (testing "enclosing def qn, and top-level keywords carry the ns"
      (is (= ["demo.core/k1" "demo.core/f" "demo.core"] (map :qn references)))
      (is (true? (:top-level? (nth references 2))))
      (is (not (:top-level? (first references)))))
    (testing "kind names a keyword occurrence"
      (is (every? #(= :keyword-reference (:kind %)) references)))
    (testing "nothing unresolved for this name"
      (is (= [] unresolved)))))

(deftest auto-resolved-keywords-resolve-through-the-ns-form
  (testing "::local inside demo.core is :demo.core/local"
    (let [{:keys [references]}
          (kw/keyword-report fixture (kw/parse-keyword-target ":demo.core/local"))]
      (is (= 1 (count references)))
      (is (true? (:auto-resolved? (first references))))))
  (testing "::o/aliased resolves to :other.ns/aliased and keeps the alias"
    (let [{:keys [references unresolved]}
          (kw/keyword-report fixture (kw/parse-keyword-target ":other.ns/aliased"))]
      (is (= 1 (count references)))
      (is (= "o" (:alias (first references))))
      (testing "an unknown alias with the same name is reported apart, never matched"
        (is (= 1 (count unresolved)))
        (is (true? (:unresolved-alias? (first unresolved))))
        (is (= 91 (:col (first unresolved))))))))

(deftest bare-target-matches-only-unqualified-keywords
  (let [{:keys [references]}
        (kw/keyword-report fixture (kw/parse-keyword-target ":frontier"))]
    (is (= 1 (count references)))
    (is (= ":frontier" (:keyword (first references))))
    (is (= 6 (:line (first references))))))

(deftest cljc-dialect-duplicates-collapse
  (let [row {:filename "/p/x.cljc" :row 1 :col 1 :ns 'a :name "b" :from 'x}
        {:keys [references]}
        (kw/keyword-report [row row] (kw/parse-keyword-target ":a/b"))]
    (is (= 1 (count references)))))

(deftest report-honours-its-contract
  (is (m/validate kw/KeywordReport
                  (kw/keyword-report fixture (kw/parse-keyword-target ":other.ns/aliased"))))
  (is (m/validate kw/KeywordReport
                  (kw/keyword-report [] (kw/parse-keyword-target ":nothing")))))
