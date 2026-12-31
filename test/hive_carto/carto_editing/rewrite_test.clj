;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.rewrite-test
  "Unit tests for U1.3 Edit-Script DSL — declarative match-rewrite over AST.

   Covers:
     - substitute-template: basic substitution + length-sorted overlap
     - rewrite-source: single, none, multi pattern matches
     - file-passes-guard?: ns-in / ns-not-in / empty
     - rewrite-file->patch: emits CartoPatch with correct qn + ensure-require
     - rewrite-file->patch: nameless contract spines, wrapper deferral, op order
     - apply-edit-script!: preview-mode does not touch disk
     - apply-edit-script!: iso-gate opts reach apply-patch! verbatim"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-carto.carto-editing.rewrite :as rw]
            [hive-carto.carto-editing.patch :as patch]
            [hive-shape.parse.forms :as forms]
            [clojure.edn :as edn]
            [hive-carto.carto-editing.patch-apply :as patch-apply])
  (:import [java.io File]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- temp-clj-file!
  "Create a tempfile with .clj suffix containing `content`. Caller must
   delete via `(.delete f)` after use."
  ^File [content]
  (let [f (File/createTempFile "rewrite-test-" ".clj")]
    (.deleteOnExit f)
    (spit f content)
    f))

(defn- flat-ops
  "Flatten a CartoPatch to its leaf-op vector."
  [p]
  (patch/flatten-patch p))

;; =============================================================================
;; substitute-template
;; =============================================================================

(deftest substitute-template-basic
  (let [out (rw/substitute-template '(reset-vals! ?a ?expr)
                                    {:a "x" :expr "(* y 2)"})]
    (is (str/includes? out "reset-vals!"))
    (is (str/includes? out "x"))
    (is (str/includes? out "(* y 2)"))
    (is (not (str/includes? out "?a")))
    (is (not (str/includes? out "?expr")))))

(deftest substitute-template-handles-overlap
  ;; ?ab and ?a both present: ?ab must NOT be clobbered by ?a substitution.
  (let [out (rw/substitute-template '(f ?ab ?a)
                                    {:a "AA" :ab "BB"})]
    (is (str/includes? out "BB"))
    (is (str/includes? out "AA"))
    ;; ?ab should be the literal "BB", not "AAb"
    (is (not (str/includes? out "AAb")))
    (is (not (str/includes? out "?")))))

(deftest substitute-template-missing-binding-throws
  (is (thrown? clojure.lang.ExceptionInfo
               (rw/substitute-template '(f ?missing) {}))))

(deftest collect-captures-distinct
  (is (= '[?a ?b]
         (rw/collect-captures '(f ?a (g ?b ?a))))))

;; =============================================================================
;; rewrite-source
;; =============================================================================

(def ^:private swap-spec
  {:where {:pattern '(swap! ?a (fn [_] ?expr))}
   :to    '(reset-vals! ?a ?expr)})

(deftest rewrite-source-single-match
  (let [src "(defn f [x] (swap! a (fn [_] (inc x))))"
        {:keys [source replacements]} (rw/rewrite-source src swap-spec)]
    (is (= 1 replacements))
    (is (str/includes? source "reset-vals!"))
    (is (not (str/includes? source "swap!")))
    ;; Captures preserved literally
    (is (str/includes? source "(inc x)"))))

(deftest rewrite-source-no-match
  (let [src "(defn f [x] (inc x))"
        {:keys [source replacements]} (rw/rewrite-source src swap-spec)]
    (is (zero? replacements))
    ;; No match → source returned exactly as-is.
    (is (= src source))))

(deftest rewrite-source-multi-match
  (let [src (str "(defn f [x] (swap! a (fn [_] (inc x))))\n"
                 "(defn g [y] (swap! b (fn [_] (dec y))))")
        {:keys [source replacements]} (rw/rewrite-source src swap-spec)]
    (is (= 2 replacements))
    (is (not (str/includes? source "swap!")))
    (is (= 2 (count (re-seq #"reset-vals!" source))))))

;; =============================================================================
;; file-passes-guard?
;; =============================================================================

(deftest file-passes-guard-ns-not-in-rejects
  (let [src "(ns foo.test) (defn x [])"]
    (is (false? (rw/file-passes-guard? src {:ns-not-in #{"foo.test"}})))))

(deftest file-passes-guard-ns-not-in-allows-other
  (let [src "(ns foo.real) (defn x [])"]
    (is (true? (rw/file-passes-guard? src {:ns-not-in #{"foo.test"}})))))

(deftest file-passes-guard-ns-in
  (let [src "(ns foo.target) (defn x [])"]
    (is (true?  (rw/file-passes-guard? src {:ns-in #{"foo.target"}})))
    (is (false? (rw/file-passes-guard? src {:ns-in #{"foo.other"}})))))

(deftest file-passes-guard-empty
  (let [src "(ns foo.bar) (defn x [])"]
    (is (true? (rw/file-passes-guard? src {})))
    (is (true? (rw/file-passes-guard? src nil)))))

;; =============================================================================
;; rewrite-file->patch
;; =============================================================================

(deftest rewrite-file-emits-replace-form
  (let [src (str "(ns foo)\n"
                 "(defn f [x] (swap! a (fn [_] (inc x))))")
        f   (temp-clj-file! src)]
    (try
      (let [{:keys [patch hits ns]} (rw/rewrite-file->patch (.getAbsolutePath f) swap-spec)
            ops (flat-ops patch)]
        (is (= "foo" ns))
        (is (= 1 (count hits)))
        (is (= "foo/f" (:qn (first hits))))
        (is (= 1 (:replacements (first hits))))
        (is (= 1 (count ops)))
        (let [op (first ops)]
          (is (= :patch/replace-form (:adt/variant op)))
          (is (= "foo/f" (:qn op)))
          (is (str/includes? (:new-body op) "reset-vals!"))))
      (finally (.delete f)))))

(deftest rewrite-file-with-ensure-require
  (let [spec (assoc swap-spec :ensure-require [{:ns "hive-dsl.atoms" :as nil}])
        src  (str "(ns foo)\n"
                  "(defn f [x] (swap! a (fn [_] (inc x))))")
        f    (temp-clj-file! src)]
    (try
      (let [{:keys [patch]} (rw/rewrite-file->patch (.getAbsolutePath f) spec)
            ops (flat-ops patch)]
        ;; Expect 1 replace-form + 1 add-require
        (is (= 2 (count ops)))
        (is (= #{:patch/replace-form :patch/add-require}
               (into #{} (map :adt/variant) ops)))
        (let [add-req (first (filter #(= :patch/add-require (:adt/variant %)) ops))]
          (is (= "hive-dsl.atoms" (:ns add-req)))))
      (finally (.delete f)))))

(deftest rewrite-file-skip-no-match
  (let [src "(ns foo) (defn f [x] (inc x))"
        f   (temp-clj-file! src)]
    (try
      (let [{:keys [patch hits]} (rw/rewrite-file->patch (.getAbsolutePath f) swap-spec)]
        (is (empty? hits))
        ;; No hits → no add-require ops emitted either
        (is (= :patch/empty (:adt/variant patch))))
      (finally (.delete f)))))

(deftest rewrite-file-respects-guard
  (let [spec (assoc-in swap-spec [:where :guard] {:ns-not-in #{"foo.test"}})
        src  (str "(ns foo.test)\n"
                  "(defn f [x] (swap! a (fn [_] (inc x))))")
        f    (temp-clj-file! src)]
    (try
      (let [{:keys [patch hits]} (rw/rewrite-file->patch (.getAbsolutePath f) spec)]
        (is (empty? hits))
        (is (= :patch/empty (:adt/variant patch))))
      (finally (.delete f)))))

;; =============================================================================
;; apply-edit-script! preview
;; =============================================================================

(deftest apply-edit-script-preview-no-mutation
  (let [src       (str "(ns foo)\n"
                       "(defn f [x] (swap! a (fn [_] (inc x))))")
        f         (temp-clj-file! src)
        spec      (assoc-in swap-spec [:where :paths] [(.getAbsolutePath f)])
        original  (slurp f)]
    (try
      (let [result (rw/apply-edit-script! spec {:preview? true})]
        (is (true? (:preview? result)))
        (is (pos? (:total-replacements result)))
        (is (= 1 (:files-with-hits result)))
        ;; Disk untouched
        (is (= original (slurp f))))
      (finally (.delete f)))))

;; =============================================================================
;; Form-type eligibility — closed-whitelist regression
;; =============================================================================

(deftest rewrite-file-hits-keyword-registered-form
  ;; (rf/reg-event-db ::boom ...) outlines as :reg-event-db with a keyword
  ;; name — outside every def* set. The rewrite must reach it.
  (let [src (str "(ns foo.events)\n"
                 "(rf/reg-event-db ::boom\n"
                 "  (fn [db _] (swap! a (fn [_] (inc db)))))\n")
        f   (temp-clj-file! src)]
    (try
      (let [{:keys [hits patch]} (rw/rewrite-file->patch (.getAbsolutePath f) swap-spec)
            ops (flat-ops patch)]
        (is (= 1 (count hits)))
        (is (= "foo.events/boom" (:qn (first hits))))
        (is (= 1 (count ops)))
        (is (= :patch/replace-form (:adt/variant (first ops))))
        (is (str/includes? (:new-body (first ops)) "reset-vals!")))
      (finally (.delete f)))))

(deftest rewrite-file-defspec-follows-outline-visibility
  ;; Contract: every NAMED outline form is rewritable. When the loaded
  ;; hive-shape names (defspec ...) the rewrite MUST hit it; when it
  ;; outlines as :other/unnamed the match is dropped while the sibling
  ;; deftest in the same file still rewrites.
  (let [src (str "(ns foo.props)\n"
                 "(defspec round-trip 50\n"
                 "  (prop/for-all [x gen/int]\n"
                 "    (swap! a (fn [_] (inc x)))))\n"
                 "(deftest sibling\n"
                 "  (is (swap! b (fn [_] (dec 1)))))\n")
        f   (temp-clj-file! src)
        outline-names-defspec? (->> (:forms (forms/file-outline src))
                                    (some #(= "round-trip" (:name %)))
                                    boolean)]
    (try
      (let [{:keys [hits]} (rw/rewrite-file->patch (.getAbsolutePath f) swap-spec)
            qns (into #{} (map :qn) hits)]
        (is (contains? qns "foo.props/sibling"))
        (if outline-names-defspec?
          (is (contains? qns "foo.props/round-trip"))
          (is (= #{"foo.props/sibling"} qns))))
      (finally (.delete f)))))

(deftest rewrite-file-never-rewrites-comment-form
  (let [src (str "(ns foo.commented)\n"
                 "(comment (swap! a (fn [_] (inc 1))))\n")
        f   (temp-clj-file! src)]
    (try
      (let [{:keys [hits patch]} (rw/rewrite-file->patch (.getAbsolutePath f) swap-spec)]
        (is (empty? hits))
        (is (= :patch/empty (:adt/variant patch))))
      (finally (.delete f)))))

;; =============================================================================
;; Nameless top-level forms — contract/annotation spines
;; =============================================================================

(defn- read-forms
  "Every LIVE top-level form of `s`, as data. A commented-out or wrapper-nested
   form never appears here, so membership proves live code, not text presence."
  [s]
  (let [rdr (java.io.PushbackReader. (java.io.StringReader. s))]
    (loop [acc []]
      (let [form (edn/read {:eof ::eof} rdr)]
        (if (= ::eof form) acc (recur (conj acc form)))))))

(def ^:private contract-src
  (str "(ns foo.contracts\n"
       "  (:require [malli.core :as m]))\n"
       "\n"
       "(m/=> a.b/f [:=> [:cat :int] :int])\n"
       "\n"
       "(t/ann a.b/f [Int :-> Int])\n"
       "\n"
       "(defn g [x] (a.b/f x))\n"))

(def ^:private relocate-spec
  {:where {:pattern 'a.b/f}
   :to    'a.c/f})

(deftest rewrite-file-reaches-nameless-contract-forms
  ;; A bare (m/=> subj …) / (t/ann subj …) outlines as NAMELESS. The rewrite
  ;; addresses it by file position, so a relocated symbol takes its contract
  ;; and annotation spines with it instead of leaving them dangling.
  (let [f    (temp-clj-file! contract-src)
        path (.getAbsolutePath f)]
    (try
      (let [{:keys [hits]} (rw/rewrite-file->patch path relocate-spec)]
        (is (= 3 (count hits)))
        (is (= #{(str path ":4:1") (str path ":6:1") "foo.contracts/g"}
               (into #{} (map :qn) hits))))
      (finally (.delete f)))))

(deftest rewrite-file-orders-positional-ops-before-named-ops
  ;; Positional coordinates describe the PRE-transaction image, so every
  ;; file-position op must run before the qn-addressed ops that could shift it.
  (let [f (temp-clj-file! contract-src)]
    (try
      (let [{:keys [patch]} (rw/rewrite-file->patch (.getAbsolutePath f)
                                                    relocate-spec)
            ops (flat-ops patch)]
        (is (= [:patch/replace-form :patch/replace-form :patch/replace-form]
               (mapv :adt/variant ops)))
        (is (= [nil nil "foo.contracts/g"] (mapv :qn ops))))
      (finally (.delete f)))))

(deftest rewrite-applies-nameless-contract-forms-as-live-code
  ;; Meaning, not text: the rewritten satellites must READ BACK as top-level
  ;; forms carrying the new symbol — a commented-out or wrapper-swallowed
  ;; replacement never survives `read-forms`.
  (let [f    (temp-clj-file! contract-src)
        spec (assoc-in relocate-spec [:where :paths] [(.getAbsolutePath f)])]
    (try
      (rw/apply-edit-script! spec {:root (.getParent f)})
      (is (= '[(ns foo.contracts (:require [malli.core :as m]))
               (m/=> a.c/f [:=> [:cat :int] :int])
               (t/ann a.c/f [Int :-> Int])
               (defn g [x] (a.c/f x))]
             (read-forms (slurp f))))
      (finally (.delete f)))))

(deftest rewrite-file-wrapper-defers-to-its-nested-definition
  ;; A descend-wrapper is nameless AND surfaces the definition nested inside it.
  ;; Only the nested definition is rewritten — emitting both would stack two
  ;; overlapping replacements on one region.
  (let [src (str "(ns foo.guarded)\n"
                 "(when (resolve 'guard)\n"
                 "  (defn h [y] (a.b/f y)))\n")
        f   (temp-clj-file! src)]
    (try
      (let [{:keys [hits patch]} (rw/rewrite-file->patch (.getAbsolutePath f)
                                                         relocate-spec)]
        (is (= [{:qn "foo.guarded/h" :replacements 1}] hits))
        (is (= 1 (count (flat-ops patch)))))
      (finally (.delete f)))))

;; =============================================================================
;; Iso-gate opt passthrough
;; =============================================================================

(deftest apply-edit-script-forwards-iso-gate-opts
  (let [captured (atom ::none)
        f        (temp-clj-file! contract-src)
        spec     (assoc-in relocate-spec [:where :paths] [(.getAbsolutePath f)])]
    (try
      (with-redefs [patch-apply/apply-patch! (fn [_patch opts]
                                               (reset! captured opts)
                                               {:ok {}})]
        (rw/apply-edit-script! spec {:scope             "hive-carto"
                                     :root              (.getParent f)
                                     :allowed-new-edges [{:from "a/b" :to "c/d"}]
                                     :skip-verify?      true}))
      (is (= {:scope             "hive-carto"
              :allowed-new-edges [{:from "a/b" :to "c/d"}]
              :skip-verify?      true}
             @captured))
      (finally (.delete f)))))

(deftest apply-edit-script-omits-unset-iso-gate-opts
  ;; An unsupplied control stays ABSENT, so apply-patch! keeps its verify-on
  ;; default rather than receiving an explicit nil.
  (let [captured (atom ::none)
        f        (temp-clj-file! contract-src)
        spec     (assoc-in relocate-spec [:where :paths] [(.getAbsolutePath f)])]
    (try
      (with-redefs [patch-apply/apply-patch! (fn [_patch opts]
                                               (reset! captured opts)
                                               {:ok {}})]
        (rw/apply-edit-script! spec {:scope "hive-carto"
                                     :root  (.getParent f)}))
      (is (= {:scope "hive-carto"} @captured))
      (finally (.delete f)))))