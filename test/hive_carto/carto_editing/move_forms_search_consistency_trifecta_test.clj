;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.carto-editing.move-forms-search-consistency-trifecta-test
  "Trifecta: surfaces the disagreement between carto_search (KG-indexed truth)
   and carto_move_forms (file-system reader) that a user observed:

     `carto_move_forms hit form-not-found even though carto_search sees the forms`

   The KG/file-system mismatch typically arises because move-forms'
   private `read-form-verbatim` ignores the `:file` field returned by
   carto-search and recomputes the path via `resolve-ns-to-file`, which
   can fail even when the KG row pins an exact :file.

   Status: GREEN as of 2026-07-21 — read-form-verbatim gained a `file*`
   arity that honors the carto-search-pinned :file; the property filters
   to Clojure rows (EDN / nil-:file rows are out of scope for the round-trip).

   - Unit:     pick a guaranteed-indexed qn from this repo (the consolidated
               kg tool's `handlers` def) and assert read-form-verbatim
               returns non-nil for it.
   - Property: any qn returned by carto-search must round-trip through
               read-form-verbatim — search-found ⇒ read-form-found.
   - Golden:   deferred until fix is implemented (per user instruction)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-carto.carto-editing.queries :as cq]
            [hive-shape.fs.ops :as file-ops]
            [hive-carto.cartography.test-support.carto-isolation :as cis]))

;; =============================================================================
;; Private-var reach (clj-kondo clean)
;; =============================================================================

(defn- read-form-verbatim
  "move-forms' private reader, resolved THROUGH THE VAR at call time.
   Variadic passthrough of (qn project-dir file)."
  [& args]
  (apply @(requiring-resolve 'hive-carto.carto-editing.move-forms/read-form-verbatim)
         args))

;; =============================================================================
;; Helpers
;; =============================================================================

(def ^:private probe-scope "hive-mcp")

(defn- project-dir-for [scope]
  (file-ops/guess-project-dir scope))

(defn- search-rows [params]
  (cq/carto-search (merge {:limit 50 :scope probe-scope} params)))

;; =============================================================================
;; 1. UNIT — a single known-indexed qn must round-trip
;; =============================================================================

(deftest search-found-form-must-be-readable
  ;; Gated on a POPULATED index, not on the host being on the classpath. The
  ;; in-memory store substitutes a store, not an index, so cold the
  ;; pre-condition cannot hold and the test must skip rather than fail on data
  ;; that was never loaded.
  (cis/when-indexed
   "search-found-form-must-be-readable" probe-scope
   (fn []
     (testing "carto-search → read-form-verbatim must agree on a known-indexed qn"
       (let [rows (search-rows {:name-pattern "all-tools"
                                :ns-pattern   "hive-mcp.tools.kg"})
             row  (first rows)]
         (is (some? row)
             "Pre-condition: carto-search must return at least one row for hive-mcp.tools.kg/all-tools")
         (when row
           (let [pdir (project-dir-for probe-scope)
                 hit  (read-form-verbatim (:qn row) pdir (:file row))]
             (is (some? hit)
                 (str "BUG: carto-search has the row " (pr-str row)
                      " but read-form-verbatim returned nil for project-dir "
                      (pr-str pdir)
                      ". This is the form-not-found regression."))
             (when hit
               (is (= (:qn row) (:qn hit))
                   "round-trip must preserve the qualified name")))))))))

;; =============================================================================
;; 2. PROPERTY — every search hit must round-trip
;; =============================================================================

(defn- gen-search-row
  "Generator that pulls real carto-search Clojure rows out of the live KG.
   Filters to rows pinning a concrete .clj/.cljc/.cljs :file — EDN rows and
   nil-:file rows are not readable by read-form-verbatim and are out of scope
   for the search⇒read round-trip property."
  []
  (let [rows (->> (search-rows {:name-pattern "" :ns-pattern ""})
                  (filter (fn [r]
                            (let [f (:file r)]
                              (and (string? f) (re-find #"\.clj[cs]?$" f)))))
                  vec)]
    (if (seq rows)
      (gen/elements rows)
      (gen/return nil))))

(tc/defspec search-and-read-agree 25
  (prop/for-all [row (gen-search-row)]
    (or (nil? row)
        (let [pdir (project-dir-for probe-scope)
              hit  (read-form-verbatim (:qn row) pdir (:file row))]
          (some? hit)))))

(deftest the-round-trip-property-is-not-vacuous
  ;; `gen-search-row` yields nil when the index has no readable rows, and the
  ;; property is `(or (nil? row) ...)`. Cold, that PASSES 25 times having
  ;; compared nothing. This is the non-vacuity control: with an index present
  ;; the generator must actually find rows.
  (cis/when-indexed
   "the-round-trip-property-is-not-vacuous" probe-scope
   (fn []
     (testing "with a populated index the generator must not starve"
       (let [rows (->> (search-rows {:name-pattern "" :ns-pattern ""})
                       (filter (fn [r]
                                 (let [f (:file r)]
                                   (and (string? f) (re-find #"\.clj[cs]?$" f))))))]
         (is (seq rows)
             (str "search-and-read-agree compared nothing: carto-search returned "
                  "no rows pinning a readable .clj/.cljc/.cljs file for scope "
                  (pr-str probe-scope))))))))
