;; Copyright (c) 2025 Pedro Gomes Branquinho
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.composites-test
  "Multimethod-aware extract-namespace tests.

   Verifies:
   - Extracting a multimethod by qn pulls defmulti + ALL defmethods as an
     atomic group, in source order (defmulti first).
   - Extracting a qn that resolves only to defmethods (no defmulti in the
     same source file) produces an actionable error.
   - Repeating a multimethod qn in source-qns doesn't duplicate work
     (dedupe by {:file :line}).
   - Metadata-tagged defmulti names (e.g. `^:private name`) resolve by the
     bare symbol, not the meta-prefixed literal."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest testing is]]
            [hive-carto.carto-editing.composites :as composites]
            [hive-carto.carto-editing.patch :as patch]
            [hive-shape.fs.ops :as file-ops]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(def ^:private ^:dynamic *temp-dir* nil)
(def ^:private ^:dynamic *source-file* nil)

(def ^:private multimethod-source
  "Source with one ^:private defmulti + three defmethods for name `apply-op`."
  (str "(ns mm.test)\n"
       "\n"
       "(defmulti ^:private apply-op\n"
       "  \"Dispatch on the first arg.\"\n"
       "  (fn [op & _] op))\n"
       "\n"
       "(defmethod apply-op :default [_ _] :default)\n"
       "\n"
       "(defmethod apply-op :add [_ v] (inc v))\n"
       "\n"
       "(defmethod apply-op :sub [_ v] (dec v))\n"))

(def ^:private orphan-defmethods-source
  "Source declaring two defmethods for `mm.test/foo` with NO defmulti —
   represents the dangling extraction case extract-namespace must refuse."
  (str "(ns mm.test)\n"
       "\n"
       "(defmethod foo :a [_] :a)\n"
       "\n"
       "(defmethod foo :b [_] :b)\n"))

;; Forward declarations — bug-fix tests + their fixtures live above
;; `write-fixture!` / `extract-opts` / `ops-of` for narrative grouping
;; (the bugs they pin sit alongside the fixtures that exercise them).
;; Bodies are only evaluated at call-time, so a forward declare is
;; sufficient for compile-order correctness.
(declare write-fixture! extract-opts ops-of
         with-multimethod-fixture with-orphan-fixture)

(def ^:private intra-ns-coupling-source
  "Two fns where alpha → helper (same-ns sibling). A cluster {alpha} alone
   must trigger the missing-cluster-deps guard because helper isn't included.

   Pins an earlier bug report."
  (str "(ns mm.test)\n"
       "\n"
       "(defn- helper [] :h)\n"
       "\n"
       "(defn- alpha [] (helper))\n"
       "\n"
       "(defn- beta  [] (alpha))\n"))

(def ^:private alias-collision-source
  "Source with an existing :as kg-edges so the recipe must disambiguate
   when the target's last segment is also kg-edges.

   Pins an earlier bug report."
  (str "(ns mm.test\n"
       "  (:require [hive-mcp.knowledge-graph.edges :as kg-edges]))\n"
       "\n"
       "(defn use-edges [] (kg-edges/add-edge! {}))\n"
       "\n"
       "(defn alpha [] :a)\n"
       "\n"
       "(defn beta  [] :b)\n"))

(defn- with-coupling-fixture [f] (write-fixture! intra-ns-coupling-source f))
(defn- with-collision-fixture [f] (write-fixture! alias-collision-source f))

(deftest cluster-with-missing-same-ns-dep-errors
  (testing "extract refuses when cluster references a same-ns def not in source-qns"
    (with-coupling-fixture
      (fn []
        (let [result (composites/extract-namespace
                       (extract-opts {:source-qns ["mm.test/alpha"]}))]
          (is (= :missing-cluster-deps (:error result))
              "structured error category emitted")
          (is (some #(= "helper" (:missing %))
                    (get-in result [:detail :missing]))
              "the missing same-ns dep is reported")
          (is (re-find #"skip-cluster-dep-guard\?"
                       (or (get-in result [:detail :hint]) ""))
              "hint mentions the bypass flag"))))))

(deftest cluster-with-all-deps-included-passes-guard
  (testing "extract proceeds when every same-ns dep is in source-qns"
    (with-coupling-fixture
      (fn []
        (let [result (composites/extract-namespace
                       (extract-opts {:source-qns ["mm.test/alpha"
                                                   "mm.test/helper"]}))]
          (is (not= :missing-cluster-deps (:error result))
              "guard does not false-trigger when deps are all included"))))))

(deftest skip-cluster-dep-guard-bypasses-check
  (testing ":skip-cluster-dep-guard? true lets a known-bad cluster through"
    (with-coupling-fixture
      (fn []
        (let [result (composites/extract-namespace
                       (extract-opts {:source-qns ["mm.test/alpha"]
                                      :skip-cluster-dep-guard? true}))]
          (is (not= :missing-cluster-deps (:error result))
              "guard skipped when caller opts in"))))))

(deftest target-alias-suffix-disambiguates-on-collision
  (testing "auto-derived alias is suffixed when source already uses it"
    (with-collision-fixture
      (fn []
        (let [result   (composites/extract-namespace
                         (extract-opts {:source-qns ["mm.test/alpha"
                                                     "mm.test/beta"]
                                        :target-ns  "mm.test.kg-edges"}))
              add-reqs (ops-of result :patch/add-require)]
          (is (not (:error result)) "patch composes without error")
          (is (seq add-reqs) "at least one add-require op for the source file")
          (is (some #(= "kg-edges-2" (:as %)) add-reqs)
              "alias is suffix-disambiguated to avoid the collision")
          (is (not-any? #(= "kg-edges" (:as %)) add-reqs)
              "the colliding base alias is never emitted"))))))

(deftest non-colliding-alias-is-preserved
  (testing "when no collision, the base alias is used as-is"
    (with-multimethod-fixture
      (fn []
        (let [result   (composites/extract-namespace
                         (extract-opts {:target-ns "mm.test.unique-alias"}))
              add-reqs (ops-of result :patch/add-require)]
          (is (some #(= "unique-alias" (:as %)) add-reqs)
              "non-colliding base alias used unchanged"))))))

(defn- write-fixture!
  "Write `source` to a temp file and bind *temp-dir* + *source-file*."
  [source f]
  (let [dir  (doto (java.io.File/createTempFile "composites-mm" "")
               (.delete)
               (.mkdirs))
        file (io/file dir "mm" "test.clj")]
    (.mkdirs (.getParentFile file))
    (spit file source)
    (try
      (binding [*temp-dir*    (.getAbsolutePath dir)
                *source-file* (.getAbsolutePath file)]
        (f))
      (finally
        (doseq [x (reverse (file-seq dir))] (.delete x))))))

(defn- with-multimethod-fixture [f] (write-fixture! multimethod-source f))
(defn- with-orphan-fixture     [f] (write-fixture! orphan-defmethods-source f))

;; =============================================================================
;; Primary helper: extract-namespace opts against the active fixture
;; =============================================================================

(defn- extract-opts
  ([] (extract-opts {}))
  ([overrides]
   (merge {:source-qns  ["mm.test/apply-op"]
           :target-ns   "mm.test.extracted"
           :target-file (str *temp-dir* "/mm/test/extracted.clj")
           :source-file *source-file*
           :visibility  :public
           :alias-mode  :none
           :scope       "mm-test-project"}
          overrides)))

(defn- ops-of [result variant]
  (->> (patch/flatten-patch result)
       (filter #(= variant (:adt/variant %)))
       vec))

;; =============================================================================
;; Multimethod grouping
;; =============================================================================

(deftest read-all-forms-by-name-collects-multimethod-group
  (testing "file-ops/read-all-forms-by-name returns defmulti + all defmethods"
    (with-multimethod-fixture
      (fn []
        (let [r (file-ops/read-all-forms-by-name
                 {:file *source-file* :qn "mm.test/apply-op"})]
          (is (nil? (:error r)))
          (is (= [:defmulti :defmethod :defmethod :defmethod]
                 (mapv :type (:forms r)))
              "defmulti first, then defmethods in source order")
          (is (apply < (map :line (:forms r)))
              "lines strictly ascending"))))))

(deftest extract-multimethod-by-qn-pulls-whole-group
  (testing "source-qns=[defmulti-qn] grabs defmulti + ALL defmethods atomically"
    (with-multimethod-fixture
      (fn []
        (let [result  (composites/extract-namespace (extract-opts))
              inserts (ops-of result :patch/insert-form)
              deletes (ops-of result :patch/delete-form)]
          (is (not (:error result)) "no error")
          (is (= 4 (count inserts))  "1 defmulti + 3 defmethods inserted")
          (is (= 4 (count deletes))  "same count of deletes in source")
          (is (re-find #"^\(defmulti" (:body (first inserts)))
              "first insert is the defmulti (source order preserved)")
          (is (every? #(re-find #"^\(defmethod" (:body %))
                      (rest inserts))
              "remaining inserts are defmethods"))))))

(deftest extract-multimethod-dedupes-on-repeated-qn
  (testing "listing the same multimethod qn twice produces a single group"
    (with-multimethod-fixture
      (fn []
        (let [result  (composites/extract-namespace
                       (extract-opts {:source-qns ["mm.test/apply-op"
                                                    "mm.test/apply-op"]}))
              inserts (ops-of result :patch/insert-form)
              deletes (ops-of result :patch/delete-form)]
          (is (= 4 (count inserts)) "no duplicate inserts")
          (is (= 4 (count deletes)) "no duplicate deletes"))))))

;; =============================================================================
;; Defmethod-without-defmulti guard
;; =============================================================================

(deftest extract-defmethod-only-qn-errors
  (testing "qn resolving only to defmethods (no defmulti in file) → error"
    (with-orphan-fixture
      (fn []
        (let [result (composites/extract-namespace
                      (extract-opts {:source-qns ["mm.test/foo"]}))]
          (is (= :unextractable-form-kind (:error result)) "extraction refused")
          (is (re-find #"without its defmulti"
                       (str (get-in result [:detail :hint])))
              "error hint names the root cause"))))))

;; =============================================================================
;; Metadata-tagged defmulti name resolution
;; =============================================================================

(deftest defmulti-meta-tagged-name-resolves-to-bare-symbol
  (testing "^:private defmulti name is unwrapped for name lookups"
    (with-multimethod-fixture
      (fn []
        (let [r (file-ops/read-all-forms-by-name
                 {:file *source-file* :qn "mm.test/apply-op"})
              defmulti-form (first (:forms r))]
          (is (= :defmulti (:type defmulti-form)))
          (is (= "apply-op" (:name defmulti-form))
              "name stripped of ^:private prefix"))))))
