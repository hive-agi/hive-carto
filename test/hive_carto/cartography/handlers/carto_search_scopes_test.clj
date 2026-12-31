;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-carto.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-carto.cartography.handlers.carto-search-scopes-test
  "Boundary tests for `handle-carto-search` :scopes (plural) plumbing.

   an earlier bug report: prior to this change the MCP handler
   silently dropped the `:scopes` arg — callers that wanted a multi-project
   OR-search got a single-project result keyed off whatever `:scope` was.
   This locks the new contract:

     * `:scopes` (vec) → de-duped, blank-stripped, pushed through to
       `cq/carto-search` as a vector. Response echoes `:scopes`.
     * `:scope`  (str) → legacy single-project path. Response echoes `:scope`.
     * Non-empty `:scopes` wins over `:scope`.
     * All-blank `:scopes` collapses to the single-scope path.

   Pipeline body is mocked at `cq/carto-search` so the test exercises ONLY
   the handler's boundary responsibilities: param coercion + dispatch +
   envelope shape."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.data.json :as json]
            [hive-carto.cartography.handlers.kg-queries :as h]
            [hive-carto.carto-editing.queries :as cq]
            [hive-carto.cartography.identity :as cid]
            [hive-carto.cartography.handlers.multi-search :as multi-search]))

(defn- parse-text [resp]
  (json/read-str (:text resp) :key-fn keyword))

;; =============================================================================
;; 1. Multi-scope (:scopes) wins + de-dup + blank-strip
;; =============================================================================

(deftest scopes-vector-de-duped-and-pushed-through
  (testing ":scopes vec is de-duped, blank-stripped, forwarded to cq/carto-search"
    (let [captured (atom nil)]
      (with-redefs [cq/carto-search (fn [params]
                                      (reset! captured params)
                                      [])]
        (h/handle-carto-search
         {:scopes ["hive-knowledge" "" "hive-knowledge" ;; dupe
                   "hive-agent"     "  "]
          :ns-pattern "hive-agent.auth"})
        (is (= ["hive-knowledge" "hive-agent"]
               (:scopes @captured))
            "blanks + dupes stripped before dispatch")
        (is (nil? (:scope @captured))
            ":scope must be nil on multi-scope path so cq/carto-search\n             does not also engage the legacy single-scope filter")))))

(deftest scopes-vector-echoed-in-envelope
  (testing "response payload echoes :scopes (not :scope) on multi-scope path"
    (with-redefs [cq/carto-search (fn [_] [])]
      (let [resp (h/handle-carto-search
                  {:scopes ["hive-knowledge" "hive-agent"]})
            body (parse-text resp)]
        (is (= "carto_search" (:command body)))
        (is (= ["hive-knowledge" "hive-agent"] (:scopes body)))
        (is (not (contains? body :scope))
            ":scope must be omitted on multi-scope path — avoid lying about\n             which single project the rows came from")))))

(deftest scopes-non-empty-wins-over-scope
  (testing "when both supplied, :scopes (non-empty) takes precedence"
    (let [captured (atom nil)]
      (with-redefs [cq/carto-search (fn [params]
                                      (reset! captured params)
                                      [])]
        (h/handle-carto-search
         {:scope  "hive-knowledge"
          :scopes ["hive-agent" "hive-dsl"]})
        (is (= ["hive-agent" "hive-dsl"] (:scopes @captured)))
        (is (nil? (:scope @captured)))))))

;; =============================================================================
;; 2. Single-scope (:scope) — legacy path preserved
;; =============================================================================

(deftest scope-singular-still-works
  (testing ":scope without :scopes routes to single-project path"
    (let [captured (atom nil)]
      (with-redefs [cq/carto-search (fn [params]
                                      (reset! captured params)
                                      [])]
        (h/handle-carto-search {:scope "hive-knowledge"})
        (is (= "hive-knowledge" (:scope @captured)))
        (is (nil? (:scopes @captured)))))))

(deftest non-blank-query-delegates-to-multi-search
  (testing "a non-blank :query routes the whole call to handle-multi-search — never a silent tag-scan (kanban 20260715200943)"
    (let [captured (atom nil)]
      (with-redefs [multi-search/handle-multi-search (fn [params]
                                                       (reset! captured params)
                                                       ::multi-search-result)
                    cq/carto-search (fn [_]
                                      (throw (ex-info "tag path must not run for :query" {})))]
        (is (= ::multi-search-result
               (h/handle-carto-search {:query "IAddon protocol definition"
                                       :scope "hive-mcp"})))
        (is (= "IAddon protocol definition" (:query @captured)))
        (is (= "hive-mcp" (:scope @captured)))))))

(deftest blank-query-stays-on-tag-path
  (testing "blank/whitespace :query is ignored — tag path runs, multi-search does not"
    (let [tag-called (atom false)]
      (with-redefs [multi-search/handle-multi-search
                    (fn [_] (throw (ex-info "multi-search must not run for blank :query" {})))
                    cq/carto-search (fn [_]
                                      (reset! tag-called true)
                                      [])]
        (h/handle-carto-search {:query "   " :scope "hive-knowledge"})
        (is @tag-called)))))

(deftest scope-singular-echoed-in-envelope
  (testing "response payload echoes :scope (not :scopes) on single-scope path"
    (with-redefs [cq/carto-search (fn [_] [])]
      (let [resp (h/handle-carto-search {:scope "hive-knowledge"})
            body (parse-text resp)]
        (is (= "hive-knowledge" (:scope body)))
        (is (not (contains? body :scopes)))))))

;; =============================================================================
;; 3. All-blank :scopes degrades to single-scope path
;; =============================================================================

(deftest empty-scopes-vector-degrades-to-single-scope
  (testing "all-blank :scopes coerces to nil, falls back to :scope"
    (let [captured (atom nil)]
      (with-redefs [cq/carto-search (fn [params]
                                      (reset! captured params)
                                      [])]
        (h/handle-carto-search {:scope  "hive-knowledge"
                                :scopes ["" "  " nil]})
        (is (= "hive-knowledge" (:scope @captured))
            "all-blank :scopes must not poison single-scope path")
        (is (nil? (:scopes @captured)))))))

;; =============================================================================
;; 4. cq/carto-search itself: :scopes plumbs to query-memory as :project-ids
;; =============================================================================
;;
;; Pin the lower-layer contract: when handle-carto-search delegates with
;; :scopes, cq/carto-search must convert that into a single :project-ids
;; OR-filtered query (one round-trip, not N), so the Qdrant store sees a
;; `project-id IN [...]` predicate instead of a single :project-id.

(deftest cq-carto-search-scopes-plumbs-to-project-ids
  (testing ":scopes vec -> single qfn call with :project-ids (OR-filter)"
    (let [calls    (atom [])
          ;; Stub the late-bound carto-facade query-entries so the
          ;; production `query-memory` resolves to our fake. Same seam
          ;; the production code uses (`try-resolve` -> requiring-resolve).
          fake-qfn (fn [opts]
                     (swap! calls conj opts)
                     ;; Return a row that survives the ns-match? + name-pred
                     ;; filters so the run-budgeted thunk produces output.
                     [{:tags ["carto" "qn:foo/bar" "ns:foo" "form:defn"]
                       :project-id "hive-knowledge"}])]
      ;; Ensure the target ns is loaded so we can intern into it.
      (require 'hive-carto.cartography.vectordb-facade)
      (let [target-ns (find-ns 'hive-carto.cartography.vectordb-facade)
            orig      (some-> (ns-resolve target-ns 'query-entries) deref)]
        (try
          (intern target-ns 'query-entries fake-qfn)
          (cq/carto-search {:scopes ["hive-knowledge" "hive-agent"]
                            :limit  10})
          (is (= 1 (count @calls)) "exactly ONE qfn call — not N round-trips")
          (is (= ["hive-knowledge" "hive-agent"]
                 (:project-ids (first @calls))))
          (is (nil? (:project-id (first @calls)))
              ":project-id must NOT be set on multi-scope path —\n               otherwise Qdrant ANDs both filters and drops every row")
          (finally
            ;; Restore the original (or unmap if it didn't exist).
            (if orig
              (intern target-ns 'query-entries orig)
              (ns-unmap target-ns 'query-entries))))))))

(deftest cq-carto-search-exact-name-pushes-name-tag
  (testing "exact name-pattern uses the indexed name:<local> tag"
    (let [calls    (atom [])
          fake-qfn (fn [opts]
                     (swap! calls conj opts)
                     ;; A CANONICAL :id, as every stored row has. Without one
                     ;; the row is indistinguishable from a pre-canonical
                     ;; fossil and search drops it (CARTO-PHANTOM-FORMS) —
                     ;; which would make this test fail for a reason that has
                     ;; nothing to do with its subject, the name: tag push.
                     [{:id (str (cid/canonical-id-for "demo.scratch/dev-helper"
                                                      "hive-knowledge"))
                       :tags ["carto" "ns:demo.scratch" "form:defn"
                              "vis:public" "qn:demo.scratch/dev-helper"
                              "name:dev-helper"]
                       :project-id "hive-knowledge"}])]
      (require 'hive-carto.cartography.vectordb-facade)
      (let [target-ns (find-ns 'hive-carto.cartography.vectordb-facade)
            orig      (some-> (ns-resolve target-ns 'query-entries) deref)]
        (try
          (intern target-ns 'query-entries fake-qfn)
          (let [rows (cq/carto-search {:scope "hive-knowledge"
                                      :name-pattern "dev-helper"
                                      :limit 10})]
            (is (= ["demo.scratch/dev-helper"] (mapv :qn rows)))
            (is (contains? (set (:tags (first @calls))) "name:dev-helper")))
          (finally
            (if orig
              (intern target-ns 'query-entries orig)
              (ns-unmap target-ns 'query-entries))))))))

(deftest cq-carto-search-scope-singular-buckets-to-project-ids
  (testing ":scope (single) -> qfn call with the canonicalized :project-ids
            alias-set bucket (NOT a bare :project-id).

            Contract changed by an earlier bug report: the :carto
            store tags scope heterogeneously (bare project-id, absolute path,
            alias), so a single scope now resolves to its alias-set bucket —
            every stored value resolving to the same project-id — instead of
            an exact single-scope match that silently returned 0 for a
            path-form scope (and missed path-tagged snippets for a
            project-id-form scope)."
    (let [calls    (atom [])
          fake-qfn (fn [opts]
                     (swap! calls conj opts)
                     [])]
      (require 'hive-carto.cartography.vectordb-facade)
      (let [target-ns (find-ns 'hive-carto.cartography.vectordb-facade)
            orig      (some-> (ns-resolve target-ns 'query-entries) deref)]
        (try
          (intern target-ns 'query-entries fake-qfn)
          (cq/carto-search {:scope "hive-knowledge" :limit 10})
          (is (= 1 (count @calls)) "exactly ONE qfn call — not N round-trips")
          (let [opts (first @calls)]
            (is (nil? (:project-id opts))
                ":project-id must NOT be set — single scope now uses :project-ids")
            (is (some? (:project-ids opts))
                ":project-ids carries the alias-set bucket")
            (is (contains? (set (:project-ids opts)) "hive-knowledge")
                "the alias-set bucket always contains the canonical project-id"))
          (finally
            (if orig
              (intern target-ns 'query-entries orig)
              (ns-unmap target-ns 'query-entries))))))))