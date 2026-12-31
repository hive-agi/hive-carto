;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.find-and-rewrite-test
  "Classical structural-refactoring fixture for recipe/find-and-rewrite.

   The important contract is match granularity versus patch granularity:
   nested matches are rewritten inside their enclosing top-level form, and
   every changed top-level form becomes one addressable CartoPatch op."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-carto.carto-editing.patch-apply :as patch-apply]
            [hive-carto.carto-editing.recipe :as recipe]
            [malli.core :as m]
            [rewrite-clj.parser :as parser]
            [hive-carto.artisan.carto.kernel.patch :as patch]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]))

(defn- temp-clj!
  [source]
  (let [file (doto (java.io.File/createTempFile "find-and-rewrite-" ".clj")
               (.deleteOnExit))]
    (spit file source)
    (.getAbsolutePath file)))

(defn- nil-comparison-request
  ([file]
   (nil-comparison-request file nil))
  ([file require-add]
   (cond->
    {:pattern    '(= nil ?x)
     :paths      [file]
     :rewrite-fn (fn [{:keys [bindings]}]
                   (str "(nil? " (:x bindings) ")"))}
     require-add (assoc :require-add require-add))))

(defn- ops-of
  [carto-patch variant]
  (filterv #(= variant (:adt/variant %))
           (patch/flatten-patch carto-patch)))

(defn- parseable?
  [source]
  (try
    (parser/parse-string-all source)
    true
    (catch Throwable _
      false)))

(defn- apply-ok!
  [carto-patch]
  (let [result (patch-apply/apply-patch! carto-patch nil)]
    (is (r/ok? result) (str "patch application failed: " (pr-str result)))
    result))

;; -----------------------------------------------------------------------------
;; Malli value-object spine
;; -----------------------------------------------------------------------------

(deftest request-and-match-schemas-are-closed-and-useful
  (let [rewrite-fn (constantly nil)
        match      {:file           "/tmp/example.clj"
                    :line           3
                    :col            7
                    :match-str      "(= nil x)"
                    :bindings       {:x "x"}
                    :enclosing-form "example/f"}
        require-add {:ns "clojure.string" :as "str"}
        request     {:pattern     '(= nil ?x)
                     :paths       ["/tmp/example.clj"]
                     :rewrite-fn  rewrite-fn
                     :require-add require-add}]
    (testing "the documented boundary values conform"
      (is (m/validate recipe/StructuralMatch match))
      (is (m/validate recipe/RequireAdd require-add))
      (is (m/validate recipe/FindAndRewriteRequest request)))
    (testing "invalid coordinates, callbacks, and typo keys are rejected"
      (is (not (m/validate recipe/StructuralMatch (assoc match :line 0))))
      (is (not (m/validate recipe/RequireAdd (assoc require-add :ns :not-a-string))))
      (is (not (m/validate recipe/FindAndRewriteRequest
                           (assoc request :rewrite-fn :not-callable))))
      (is (not (m/validate recipe/FindAndRewriteRequest
                           (assoc request :require-ad require-add)))))))

;; -----------------------------------------------------------------------------
;; Canonical fixture: nested (= nil x) -> (nil? x)
;; -----------------------------------------------------------------------------

(def ^:private two-match-source
  (str "(ns fixture.nil-comparison)\n\n"
       "(defn nil-comparisons\n"
       "  \"Keep this wrapper, docstring, and argument vector.\"\n"
       "  [a b]\n"
       "  [(= nil a)\n"
       "   (when b (= nil b))])\n"))

(deftest two-nested-matches-yield-one-whole-form-patch
  (let [file         (temp-clj! two-match-source)
        planned      (recipe/find-and-rewrite
                      (nil-comparison-request
                       file {:ns "clojure.string" :as "str"}))
        replacements (ops-of planned :patch/replace-form)
        requires     (ops-of planned :patch/add-require)
        op           (first replacements)]
    (testing "match count does not leak into patch granularity"
      (is (= 1 (count replacements))
          "both nested edits belong to one enclosing defn replacement")
      (is (= 1 (count requires))
          "one affected file gets one require, not one per nested match")
      (is (= "fixture.nil-comparison/nil-comparisons" (patch/op-qn op)))
      (is (= file (patch/op-file op)))
      (is (= 2 (count (re-seq #"\(nil\? " (:new-body op)))))
      (is (str/includes? (:new-body op) "(defn nil-comparisons")
          "replace-form carries the complete addressable top-level form")
      (is (str/includes? (:new-body op)
                         "Keep this wrapper, docstring, and argument vector.")))))

(deftest applying-the-planned-patch-preserves-the-enclosing-defn
  (let [file    (temp-clj! two-match-source)
        planned (recipe/find-and-rewrite (nil-comparison-request file))]
    (apply-ok! planned)
    (let [after (slurp file)]
      (is (parseable? after))
      (is (str/includes? after "(defn nil-comparisons"))
      (is (str/includes? after
                         "Keep this wrapper, docstring, and argument vector."))
      (is (str/includes? after "[a b]"))
      (is (= 2 (count (re-seq #"\(nil\? " after))))
      (is (not (str/includes? after "(= nil"))))))

(deftest skipped-matches-produce-no-patch-and-no-require
  (let [file    (temp-clj! two-match-source)
        planned (recipe/find-and-rewrite
                 {:pattern     '(= nil ?x)
                  :paths       [file]
                  :rewrite-fn  (constantly nil)
                  :require-add {:ns "clojure.string" :as "str"}})]
    (is (= :patch/empty (:adt/variant planned)))
    (is (empty? (patch/flatten-patch planned)))
    (is (= two-match-source (slurp file)))))

(defspec every-match-composes-into-one-enclosing-form-patch 50
  (prop/for-all [match-count (gen/choose 1 12)]
                (let [site     "(= nil (first xs))"
                      source   (str "(ns fixture.property)\n\n"
                                    "(defn all-nil? [xs]\n  ["
                                    (str/join "\n   " (repeat match-count site))
                                    "])\n")
                      file     (temp-clj! source)
                      planned  (recipe/find-and-rewrite (nil-comparison-request file))
                      replaces (ops-of planned :patch/replace-form)
                      op        (first replaces)]
                  (and (= 1 (count replaces))
                       (= file (patch/op-file op))
                       (= "fixture.property/all-nil?" (patch/op-qn op))
                       (= match-count
                          (count (re-seq #"\(nil\? " (:new-body op))))))))

;; -----------------------------------------------------------------------------
;; Addressability beyond defn
;; -----------------------------------------------------------------------------

(deftest nested-rewrite-addresses-a-defrecord-by-its-qualified-name
  (let [source  (str "(ns fixture.record)\n\n"
                     "(defrecord Box [value]\n"
                     "  Object\n"
                     "  (toString [_] (str (= nil value))))\n")
        file    (temp-clj! source)
        planned (recipe/find-and-rewrite (nil-comparison-request file))
        replacements (ops-of planned :patch/replace-form)
        op      (first replacements)]
    (is (= 1 (count replacements)))
    (is (= "fixture.record/Box" (patch/op-qn op)))
    (is (= file (patch/op-file op)))
    (is (str/includes? (:new-body op) "(defrecord Box"))
    (apply-ok! planned)
    (let [after (slurp file)]
      (is (parseable? after))
      (is (str/includes? after "(defrecord Box"))
      (is (str/includes? after "(nil? value)")))))

(deftest nested-rewrite-addresses-exactly-one-defmethod-dispatch
  (let [source  (str "(ns fixture.dispatch)\n\n"
                     "(defmulti render :kind)\n"
                     "(defmethod render :json [x] (= nil x))\n"
                     "(defmethod render :text [x] (identical? nil x))\n")
        file    (temp-clj! source)
        planned (recipe/find-and-rewrite (nil-comparison-request file))
        replacements (ops-of planned :patch/replace-form)
        op      (first replacements)]
    (is (= 1 (count replacements)))
    (is (= "fixture.dispatch/render::json" (patch/op-qn op))
        "the dispatch discriminator prevents the defmulti/sibling ambiguity")
    (is (= file (patch/op-file op)))
    (is (str/includes? (:new-body op) "(defmethod render :json"))
    (apply-ok! planned)
    (let [after (slurp file)]
      (is (parseable? after))
      (is (str/includes? after "(defmulti render :kind)"))
      (is (str/includes? after
                         "(defmethod render :json [x] (nil? x))"))
      (is (str/includes? after
                         "(defmethod render :text [x] (identical? nil x))")))))
