;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-carto.cartography.refs-kg-test
  "Unit coverage for the KG-backed ReferenceSource adapter. Every test injects
   PURE stub query fns (no real KG / carto facade), proving the domain core
   `reference-report` assembles references / definitions / ambiguity identically
   over stored-edge data as over live clj-kondo data — i.e. the port holds and
   the second adapter is a drop-in."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.cartography.refs :as refs]
            [hive-carto.cartography.refs-kg :as rkg]))

;; =============================================================================
;; stub builder — a KGSource backed by plain fixture maps
;; =============================================================================

(defn- stub-source
  "A KGSource whose resolve-qns / callers / defs are served from plain maps:
   {:qns {bare-name -> [qn ...]} :callers {qn -> [row ...]} :defs {qn -> [row ...]}}."
  [{:keys [qns callers defs]}]
  (rkg/kg-source "test"
    {:resolve-qns (fn [t] (if (refs/qualified? t)
                            [(str (:ns t) "/" (:name t))]
                            (get qns (:name t) [])))
     :callers     (fn [qn] (get callers qn []))
     :defs        (fn [qn] (get defs qn []))}))

(def ^:private src
  (stub-source
   {:qns     {"foo" ["target.ns/foo" "other.ns/foo"]}
    :callers {"target.ns/foo" [{:qn "a.ns/caller-1" :file "/p/a.clj" :line 10 :confidence 0.9}
                               {:qn "b.ns/caller-2" :file "/p/b.clj" :line 20 :confidence 0.8}]
              "other.ns/foo"  [{:qn "d.ns/caller-3" :file "/p/d.clj" :line 8 :confidence 0.7}]}
    :defs    {"target.ns/foo" [{:qn "target.ns/foo" :file "/p/t.clj" :line 1 :col 1}]
              "other.ns/foo"  [{:qn "other.ns/foo" :file "/p/o.clj" :line 1 :col 1}]}}))

;; =============================================================================
;; reference-report over KGSource — the port-holds proof
;; =============================================================================

(deftest kgsource-qualified
  (let [{:keys [references definitions ambiguous-namespaces]}
        (refs/reference-report src (refs/parse-target "target.ns/foo"))]
    (testing "stored callers become :reference hits resolving to the target"
      (is (= 2 (count references)))
      (is (every? #(= :reference (:kind %)) references))
      (is (= #{"target.ns"} (set (map :ref-to references))))
      (is (= #{"foo"} (set (map :name references)))))
    (testing "the edge :confidence is carried onto the hit"
      (is (= [0.9 0.8] (map :confidence references))))
    (testing "the def site is returned separately (never as a reference)"
      (is (= 1 (count definitions)))
      (is (= :definition (:kind (first definitions))))
      (is (not-any? #(= :definition (:kind %)) references)))
    (testing "a qualified target is unambiguous"
      (is (nil? ambiguous-namespaces)))))

(deftest kgsource-bare-is-ambiguous
  (let [{:keys [references definitions ambiguous-namespaces]}
        (refs/reference-report src (refs/parse-target "foo"))]
    (testing "a bare name fans out to every matching qn across namespaces"
      (is (= 3 (count references)))
      (is (= #{"target.ns" "other.ns"} (set (map :ref-to references)))))
    (testing "both def sites are returned"
      (is (= 2 (count definitions))))
    (testing "ambiguity is flagged with the distinct namespaces"
      (is (= #{"target.ns" "other.ns"} (set ambiguous-namespaces))))))

(deftest kgsource-miss
  (testing "a qn with no stored edges yields empty, not an error"
    (let [{:keys [references definitions]}
          (refs/reference-report src (refs/parse-target "target.ns/absent"))]
      (is (= [] references))
    (is (= [] definitions)))))

(deftest kgsource-keeps-literal-and-legacy-rows-but-excludes-derived-edges
  (let [source (stub-source
                {:callers {"target.ns/foo"
                           [{:qn "a/literal" :file "/p/a.clj" :line 10 :col 4
                             :source-type :automated}
                            {:qn "b/legacy" :file "/p/b.clj" :line 20}
                            {:qn "c/derived" :file "/p/c.clj" :line 30
                             :source-type :macroexpanded}
                            {:qn "d/runtime" :file "/p/d.clj" :line 40
                             :source-type :runtime}]}
                 :defs {}})
        report (refs/reference-report source (refs/parse-target "target.ns/foo"))]
    (testing "literal source edges remain candidates for exact parity"
      (is (= #{"a/literal" "b/legacy"}
             (set (map :qn (:references report))))))
    (testing "derived graph facts do not masquerade as source references"
      (is (not (some #{"c/derived" "d/runtime"}
                     (map :qn (:references report))))))))

;; =============================================================================
;; composite-source — union of sources over the same port
;; =============================================================================

(deftest composite-unions-and-dedups
  (testing "a CompositeSource concatenates its sources' hits, then normalize dedups identicals"
    (let [s1 (stub-source {:callers {"t.ns/f" [{:qn "a/x" :file "/p/a.clj" :line 1 :confidence 1.0}]}
                           :defs    {"t.ns/f" [{:qn "t.ns/f" :file "/p/t.clj" :line 1 :col 1}]}})
          s2 (stub-source {:callers {"t.ns/f" [{:qn "a/x" :file "/p/a.clj" :line 1 :confidence 1.0}
                                               {:qn "b/y" :file "/p/b.clj" :line 2 :confidence 1.0}]}
                           :defs    {"t.ns/f" [{:qn "t.ns/f" :file "/p/t.clj" :line 1 :col 1}]}})
          {:keys [references definitions]}
          (refs/reference-report (refs/composite-source [s1 s2]) (refs/parse-target "t.ns/f"))]
      (is (= 2 (count references)) "a/x from both sources collapses; b/y survives")
      (is (= ["a/x" "b/y"] (map :qn references)) "sorted by source location")
      (is (= 1 (count definitions)) "identical def site deduped"))))

;; =============================================================================
;; caller-row->hit — projection contract (property)
;; =============================================================================

(def ^:private row-gen
  (gen/let [caller gen/symbol
            file   gen/string-alphanumeric
            line   gen/nat
            conf   (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false})]
    {:qn (str caller) :file file :line line :confidence conf}))

(defspec caller-row->hit-carries-target-and-edge 200
  (prop/for-all [row row-gen]
    (let [target {:ns "t.ns" :name "foo"}
          hit    (rkg/caller-row->hit target row)]
      (and (= :reference (:kind hit))
           (= "t.ns" (:ref-to hit))          ; ref-to comes from the TARGET, not the row
           (= "foo" (:name hit))
           (= (:qn row) (:qn hit))           ; qn is the enclosing caller def
           (= (:confidence row) (:confidence hit))))))
