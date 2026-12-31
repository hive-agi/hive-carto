;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.detectors.verify-rung-test
  "Unit tests for the verify-rung detector. The evidence extractors are pure
   (fixture strings, fully deterministic); classify-scope/coverage/run-fn are
   exercised with `cq/carto-search` + `slurp` redef'd so no live carto index
   or filesystem is touched."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.set :as set]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-carto.cartography.detectors.verify-rung :as vr]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.artisan.carto.read.callees :as callees]))

(def ^:private fixture-src
  (str "(ns my.ns (:require [malli.core :as m] [ansatz.core :as a] [typed.clj.runtime :as t]))\n"
       "(m/=> mul [:=> [:cat :int :int] :int])\n"
       "(defn mul [x y] (* x y))\n"
       "(defn plain [z] z)\n"
       "(t/ann annotated [:-> :int :int])\n"
       "(defn annotated [w] w)\n"
       "(a/defn proved [q] q)\n"
       "(defn- priv [] 1)\n"))

(deftest evidence-extraction-is-precise
  (testing "qualified-head-subjects matches only alias-qualified heads"
    (is (= #{"proved"} (vr/qualified-head-subjects fixture-src #{"defn" "theorem"}))
        "a/defn matches; plain defn (unqualified head) does not")
    (is (= #{"annotated"} (vr/qualified-head-subjects fixture-src #{"ann"}))))
  (testing "file-evidence buckets each rung's signal by subject"
    (let [ev (vr/file-evidence fixture-src)]
      (is (= #{"mul"}       (:malli ev)))
      (is (= #{"annotated"} (:typed ev)))
      (is (= #{"proved"}    (:proof ev))))))

(deftest rung-of-picks-highest-evidence
  (let [ev (vr/file-evidence fixture-src)]
    (is (= 5 (vr/rung-of "proved" ev)))
    (is (= 3 (vr/rung-of "annotated" ev)))
    (is (= 2 (vr/rung-of "mul" ev)))
    (is (= 1 (vr/rung-of "plain" ev)))
    (is (= 1 (vr/rung-of "unknown" ev)) "no evidence → structural baseline")))

(defn- with-fixture-scope [f]
  (with-redefs [cq/carto-search (fn [_]
                                  [{:qn "my.ns/mul"       :file "/f.clj" :line 3  :type "defn"  :visibility "public"}
                                   {:qn "my.ns/plain"     :file "/f.clj" :line 4  :type "defn"  :visibility "public"}
                                   {:qn "my.ns/annotated" :file "/f.clj" :line 6  :type "defn"  :visibility "public"}
                                   {:qn "my.ns/proved"    :file "/f.clj" :line 7  :type "defn"  :visibility "public"}
                                   {:qn "my.ns/priv"      :file "/f.clj" :line 8  :type "defn"  :visibility "private"}])
                slurp          (fn [_] fixture-src)
                callees/batch-call-edges-by-qn (fn [_] {:qn->caller-cnt {"my.ns/plain" 3 "my.ns/mul" 1}})]
    (f)))

(deftest classify-scope-integration
  (with-fixture-scope
    (fn []
      (let [by-qn (into {} (map (juxt :qn :rung)) (vr/classify-scope "any"))]
        (testing "each public defn gets its highest rung; privates excluded"
          (is (= 2 (by-qn "my.ns/mul")))
          (is (= 1 (by-qn "my.ns/plain")))
          (is (= 3 (by-qn "my.ns/annotated")))
          (is (= 5 (by-qn "my.ns/proved")))
          (is (nil? (by-qn "my.ns/priv")) "private defn is not classified"))))))

(deftest coverage-is-the-gradient
  (with-fixture-scope
    (fn []
      (let [cov (vr/coverage "any")]
        (is (= 4 (:total cov)))
        (is (= {1 1, 2 1, 3 1, 5 1} (:by-rung cov)))
        (is (= 25.0 (get-in cov [:pct 1])))))))

(deftest run-fn-flags-below-target
  (with-fixture-scope
    (fn []
      (testing "default target rung 2 → only the rung-1 fn is flagged"
        (let [flagged (set (map :qn (vr/run-fn {:scope "any"})))]
          (is (= #{"my.ns/plain"} flagged))))
      (testing ":max-rung 3 → rung-1 and rung-2 flagged"
        (let [flagged (set (map :qn (vr/run-fn {:scope "any" :max-rung 3})))]
          (is (= #{"my.ns/plain" "my.ns/mul"} flagged))))
      (testing "blank scope → no results"
        (is (empty? (vr/run-fn {:scope "  "})))))))

(deftest materialize-and-coverage-datalog
  (with-fixture-scope
    (fn []
      (testing "materialize-form-rows yields one EAV row per distinct :form/qn"
        (let [rows (vr/materialize-form-rows "any")]
          (is (= 4 (count rows)))
          (is (= 4 (count (distinct (map :form/qn rows)))))
          (is (every? #(= :public (:form/visibility %)) rows))))
      (testing "coverage-datalog: by-rung sums to total; all ladder rungs present; carries the query"
        (let [cov (vr/coverage-datalog "any")]
          (is (= 4 (:total cov)))
          (is (= {1 1, 2 1, 3 1, 5 1} (:by-rung cov)))
          (is (= (reduce + (vals (:by-rung cov))) (:total cov)))
          (is (= #{1 2 3 5} (set (keys (:by-rung cov)))))
          (is (string? (:query cov)))))
      (testing "coverage delegates to coverage-datalog (same by-rung, drops :query)"
        (let [c (vr/coverage "any")]
          (is (= (:by-rung (vr/coverage-datalog "any")) (:by-rung c)))
          (is (nil? (:query c))))))))

(deftest materialize-dedupes-duplicate-qns
  (with-redefs [vr/classify-scope (constantly
                                   [{:qn "n/a" :file "/f" :line 1 :rung 1}
                                    {:qn "n/a" :file "/f" :line 1 :rung 1}
                                    {:qn "n/b" :file "/f" :line 2 :rung 2}])]
    (let [rows (vr/materialize-form-rows "any")]
      (is (= 2 (count rows)) "a duplicate qn collapses to a single row")
      (is (= #{"n/a" "n/b"} (set (map :form/qn rows)))))))

(deftest materialize-strips-nil-attributes
  (testing "a nil :line yields a row WITHOUT :form/line, not one carrying nil"
    (with-redefs [vr/classify-scope (constantly
                                     [{:qn "n/tagless" :file "/f" :line nil :rung 1}])]
      (let [row (first (vr/materialize-form-rows "any"))]
        (is (not (contains? row :form/line)))
        (is (= "n/tagless" (:form/qn row)))))))

(deftest materialize-last-occurrence-wins
  (testing "when a qn appears twice the LAST row survives"
    (with-redefs [vr/classify-scope (constantly
                                     [{:qn "n/a" :file "/first" :line 1 :rung 1}
                                      {:qn "n/a" :file "/last" :line 9 :rung 3}])]
      (let [row (first (vr/materialize-form-rows "any"))]
        (is (= "/last" (:form/file row)))
        (is (= 3 (:form/rung row)))))))

(deftest run-fn-ranks-by-fan-in
  (with-redefs [vr/classify-scope (constantly
                                   [{:qn "n/hi"  :file "/f" :line 1 :rung 1}
                                    {:qn "n/lo"  :file "/f" :line 2 :rung 1}
                                    {:qn "n/mid" :file "/f" :line 3 :rung 1}])
                callees/batch-call-edges-by-qn (fn [_] {:qn->caller-cnt {"n/hi" 20 "n/mid" 5 "n/lo" 1}})]
    (let [rows (vr/run-fn {:scope "any"})]
      (testing "rows carry :fan-in and are ordered by fan-in DESC"
        (is (= ["n/hi" "n/mid" "n/lo"] (map :qn rows)))
        (is (= [20 5 1] (map :fan-in rows))))
      (testing ":confidence is monotonically non-increasing with the DESC fan-in order"
        (is (apply >= (map :confidence rows))))
      (testing ":confidence = fanin/(fanin+5)"
        (is (< (Math/abs (- (:confidence (first rows)) (/ 20.0 25.0))) 1e-9))))))

(deftest materialize-tolerates-nil-line
  (testing "a public defn with no parseable line: tag (nil :line) does not crash the datalog path"
    (with-redefs [vr/classify-scope (constantly
                                     [{:qn "n/tagless" :file "/f" :line nil :rung 1}
                                      {:qn "n/ok"      :file "/f" :line 5   :rung 2}])]
      (let [cov (vr/coverage-datalog "any")]
        (is (= 2 (:total cov)))
        (is (= {1 1, 2 1, 3 0, 5 0} (:by-rung cov)))))))

(def ^:private fixture-src-tm
  (str "(ns tm.ns (:require [typed.clojure :as t] [hive-spi.schema.typed-ann :as sta]))\n"
       "(defn schema-typed [x] x)\n"
       "(sta/ann-op schema-typed [:map])\n"
       "(defn hand-typed [y] y)\n"
       "(t/ann hand-typed [t/AnyInteger :-> t/AnyInteger])\n"
       "(defn untyped [z] z)\n"))

(deftest ann-op-is-schema-derived-rung3
  (let [ev (vr/file-evidence fixture-src-tm)]
    (testing "typed.malli ann-op subject is Rung-3 typed evidence AND schema-derived"
      (is (contains? (:typed ev) "schema-typed"))
      (is (contains? (:typed-malli ev) "schema-typed"))
      (is (= 3 (vr/rung-of "schema-typed" ev))))
    (testing "bare t/ann is Rung-3 typed but NOT schema-derived"
      (is (contains? (:typed ev) "hand-typed"))
      (is (not (contains? (:typed-malli ev) "hand-typed")))
      (is (= 3 (vr/rung-of "hand-typed" ev))))
    (testing "ann-op subject is not misclassified as a proof (rung 5) subject"
      (is (not (contains? (:proof ev) "schema-typed"))))))

(deftest classify-scope-records-typed-provenance
  (with-redefs [cq/carto-search (fn [_]
                                  [{:qn "tm.ns/schema-typed" :file "/tm.clj" :line 2 :type "defn" :visibility "public"}
                                   {:qn "tm.ns/hand-typed"   :file "/tm.clj" :line 4 :type "defn" :visibility "public"}
                                   {:qn "tm.ns/untyped"      :file "/tm.clj" :line 6 :type "defn" :visibility "public"}])
                slurp (fn [_] fixture-src-tm)]
    (let [by-qn (into {} (map (juxt :qn identity)) (vr/classify-scope "any"))]
      (testing "schema-projected ann-op row → :typed-via :malli-derived"
        (is (= 3 (:rung (by-qn "tm.ns/schema-typed"))))
        (is (= :malli-derived (:typed-via (by-qn "tm.ns/schema-typed")))))
      (testing "hand-written t/ann row → :typed-via :hand-written"
        (is (= 3 (:rung (by-qn "tm.ns/hand-typed"))))
        (is (= :hand-written (:typed-via (by-qn "tm.ns/hand-typed")))))
      (testing "a rung-1 row carries no :typed-via provenance key"
        (is (= 1 (:rung (by-qn "tm.ns/untyped"))))
        (is (not (contains? (by-qn "tm.ns/untyped") :typed-via)))))))

(def ^:private tri-cases
  {:ann-op   "(ns c (:require [hive-spi.schema.typed-ann :as sta]))\n(defn f [x] x)\n(sta/ann-op f [:map])\n"
   :bare-ann "(ns c (:require [typed.clojure :as t]))\n(defn f [x] x)\n(t/ann f [:-> :int :int])\n"
   :mixed    "(ns c (:require [typed.clojure :as t] [hive-spi.schema.typed-ann :as sta] [malli.core :as m]))\n(defn f [x] x)\n(sta/ann-op f [:map])\n(defn g [y] y)\n(t/ann g [:-> :int :int])\n(m/=> g [:=> [:cat :int] :int])\n"
   :malli    "(ns c (:require [malli.core :as m]))\n(m/=> f [:=> [:cat :int] :int])\n(defn f [x] x)\n"
   :plain    "(ns c)\n(defn f [x] x)\n"})

(defn- ev->stable
  "Normalize file-evidence output to a stable, snapshot-friendly shape:
   each evidence set -> a sorted vector, keys in a sorted map."
  [ev]
  (into (sorted-map) (map (fn [[k v]] [k (vec (sort v))])) ev))

(def ^:private gen-ann-op-source
  (gen/let [names (gen/vector-distinct (gen/elements ["aa" "bb" "cc" "dd" "ee"])
                                       {:min-elements 1 :max-elements 5})]
    (str "(ns g (:require [hive-spi.schema.typed-ann :as sta]))\n"
         (apply str (for [n names]
                      (str "(defn " n " [x] x)\n(sta/ann-op " n " [:map])\n"))))))

(deftrifecta file-evidence-trifecta
  hive-carto.cartography.detectors.verify-rung/file-evidence
  {:golden-path "test/golden/verify_rung_file_evidence.edn"
   :cases       tri-cases
   :xf          ev->stable
   :gen         gen-ann-op-source
   :pred        (fn [ev]
                  (and (set/subset? (:typed-malli ev) (:typed ev))
                       (= (:typed ev) (:typed-malli ev))
                       (boolean (seq (:typed-malli ev)))))
   :num-tests   100
   :mutations   [["ann-op-not-schema-derived"
                  (fn [src] (assoc (vr/file-evidence src) :typed-malli #{}))]
                 ["ann-op-leaks-to-proof"
                  (fn [src] (let [ev (vr/file-evidence src)]
                              (update ev :proof into (:typed-malli ev))))]
                 ["bare-ann-dropped-from-typed"
                  (fn [src] (let [ev (vr/file-evidence src)]
                              (assoc ev :typed (:typed-malli ev))))]]})
